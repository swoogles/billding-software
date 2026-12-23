package com.billding.list

import com.billding.platform.testkit.TestDatabase
import com.billding.platform.push.{Pusher, PushSubscriptions, Vault}
import com.billding.platform.testkit.{Chromium, LocalServer}
import com.microsoft.playwright.{Locator, Page}
import zio.*
import zio.test.*

import java.nio.file.{Files, Path, Paths}

/** Groceries on a phone, through the real server: add, merge, check off, Done shopping. */
object ListE2eSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  /** Screenshots go to the repo's test-output/list/ (not committed). */
  private val shots: Path =
    val root = Iterator.iterate(Paths.get("").toAbsolutePath)(_.getParent).takeWhile(_ != null).find(p => Files.exists(p.resolve("build.sbt")) && Files.exists(p.resolve("apps")))
    root.getOrElse(Paths.get("")).resolve("test-output/list")

  private def shot(page: Page, name: String): Unit =
    Files.createDirectories(shots)
    page.screenshot(new Page.ScreenshotOptions().setPath(shots.resolve(name)))

  def spec = suite("List on a phone")(
    test("add, merge, check off, Done shopping, and Undo") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              Chromium.countBursts(page)
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              val field = page.getByLabel("Add items")
              field.fill("2 cups flour, milk, bananas")
              field.press("Enter")
              page.locator(".checklist-name", new Page.LocatorOptions().setHasText("bananas")).waitFor()
              field.fill("1 cup flour")
              page.getByText("Add", new Page.GetByTextOptions().setExact(true)).click()
              page.getByText("3 cups").waitFor()
              val flourRows = page.locator(".checklist-name", new Page.LocatorOptions().setHasText("flour")).count()
              val headings  = page.locator(".checklist-group h2").allTextContents()
              shot(page, "m3-1-added.png")
              page.getByLabel("Edit: flour").click()
              page.locator(".sheet--open").getByText("Pantry").waitFor()
              page.waitForTimeout(400)
              shot(page, "m3-2-item-sheet.png")
              page.keyboard().press("Escape")

              page.locator(".checklist-row", new Page.LocatorOptions().setHasText("milk")).locator("input").click()
              page.getByText("milk checked off").waitFor()
              // Checked off: out of its section (which goes, being empty) and into Done at the bottom.
              page.locator(".checklist-row--checked").waitFor()
              val afterCheck = page.locator(".checklist-group h2").allTextContents()
              val inDone     = page.locator(".checklist-group").last().locator(".checklist-name").allTextContents()
              page.getByText("Start shopping").click()
              page.getByLabel("Another store").fill("Clark's Market")
              page.getByText("Go", new Page.GetByTextOptions().setExact(true)).click()
              page.getByText("At Clark's Market").waitFor()
              page.waitForTimeout(400) // the sheet slides away
              shot(page, "m3-3-shopping.png")

              val before = Chromium.bursts(page)
              page.getByText("Done shopping (1)").click()
              page.getByText("1 item put away").waitFor()
              page.waitForFunction(s"window.__bursts === ${before + 3}") // the big finish
              page.locator(".checklist-name", new Page.LocatorOptions().setHasText("milk")).waitFor(
                new com.microsoft.playwright.Locator.WaitForOptions().setState(com.microsoft.playwright.options.WaitForSelectorState.DETACHED)
              )
              shot(page, "m3-4-done.png")
              page.locator(".undo-button").click()
              page.locator(".checklist-row--checked", new Page.LocatorOptions().setHasText("milk")).waitFor()
              // Grocery mode: just "Groceries", no list picker.
              val title   = page.locator(".list-title").textContent()
              val pickers = page.getByLabel("Switch list").count()

              assertTrue(
                title == "Groceries", pickers == 0,
                flourRows == 1,
                headings.toArray.toList == List("Produce", "Dairy & Eggs", "Pantry"),
                afterCheck.toArray.toList == List("Produce", "Pantry", "Done"),
                inDone.toArray.toList == List("milk"),
              )
            }
          }
        yield result
      }
    } @@ withDb,
    test("typing offers what this list has had before, and only this list; a tap adds it") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          store   = ListStore(ds)
          _      <- store.createList("bday", "Birthday", Api.Kind.Gifts)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              val field = page.getByLabel("Add items")
              val chips = page.locator(".suggestions .chip")
              def row(name: String) = page.locator(".checklist-row", new Page.LocatorOptions().setHasText(name))
              page.navigate(s"$base/lists/bday")
              page.getByText("Nothing on Birthday yet").waitFor()
              field.fill("Ana: mittens")
              field.press("Enter")
              row("mittens").waitFor()

              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              field.fill("milk, mild salsa, flour")
              field.press("Enter")
              row("mild salsa").waitFor()
              page.waitForTimeout(500) // the suggestions are fetched again
              row("milk").locator("input").click()
              page.locator(".undo-bar").waitFor()
              field.click()
              field.pressSequentially("eggs, 2 mi")
              chips.first().waitFor()
              val offered = chips.allTextContents().toArray.toList.map(_.toString).toSet
              page.waitForTimeout(400)
              val clear = page.evaluate("document.querySelector('.undo-bar').getBoundingClientRect().bottom <= document.querySelector('.suggestions').getBoundingClientRect().top + 1").toString
              shot(page, "suggestions.png")
              chips.getByText("mild salsa").click()
              row("eggs").waitFor()
              val left    = chips.count()
              val typed   = field.inputValue()
              val focused = page.evaluate("document.activeElement.getAttribute('aria-label')").toString
              assertTrue(offered == Set("milk", "mild salsa"), clear == "true", left == 0, typed == "", focused == "Add items")
            }
          }
        yield result
      }
    } @@ withDb,
    test("shopping at a store: the aisle question after a check-off, Skip, an answer, and the item under its aisle") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              val field = page.getByLabel("Add items")
              field.fill("crushed tomatoes, bananas, milk, bread")
              field.press("Enter")
              def row(name: String) = page.locator(".checklist-row", new Page.LocatorOptions().setHasText(name))
              row("bread").waitFor()
              page.getByText("Start shopping").click()
              page.getByLabel("Another store").fill("Clark's Market")
              page.getByText("Go", new Page.GetByTextOptions().setExact(true)).click()
              page.getByText("At Clark's Market").waitFor()
              page.waitForTimeout(600) // the sheet slides away and the server's view (which rows to ask about) is drawn
              val gone = new com.microsoft.playwright.Locator.WaitForOptions().setState(com.microsoft.playwright.options.WaitForSelectorState.DETACHED)

              row("bananas").locator("input").click()
              page.getByText("What aisle is bananas on?").waitFor()
              page.locator(".ask-skip").click()
              page.locator(".ask-bar").waitFor(gone)
              page.waitForTimeout(300)
              // Skipped at this store: unticking and ticking again doesn't ask.
              row("bananas").locator("input").click()
              row("bananas").locator("input").click()
              page.waitForTimeout(300)
              val askedAgain = page.locator(".ask-bar").count()

              row("crushed tomatoes").locator("input").click()
              page.getByText("What aisle is crushed tomatoes on?").waitFor()
              val numeric = page.locator(".ask-input").getAttribute("inputmode")
              page.waitForTimeout(300)
              shot(page, "m6-1-aisle-prompt.png")
              page.locator(".ask-input").fill("7")
              page.locator(".ask-input").press("Enter")
              // Checked off, so it's in Done, saying its aisle; next trip it's listed under it.
              row("crushed tomatoes").getByText("Aisle 7").waitFor()
              page.locator(".ask-bar").waitFor(gone)
              val headings   = page.locator(".checklist-group h2").allTextContents()
              page.locator(".undo-bar").waitFor(gone.setTimeout(10000))
              shot(page, "m6-2-aisle-sorted.png")

              // The item's Sheet shows (and can change) the aisle at this store.
              page.getByLabel("Edit: crushed tomatoes").click()
              val sheetAisle = page.getByLabel("Aisle at Clark's Market").inputValue()
              page.waitForTimeout(400)
              shot(page, "m6-3-item-aisle.png")
              page.keyboard().press("Escape")

              page.getByText("Done shopping (2)").click()
              page.getByText("2 items put away").waitFor()
              row("crushed tomatoes").waitFor(gone)

              // A later trip to the same store: bananas (skipped) and tomatoes (aisle 7) aren't asked about.
              page.locator(".undo-bar").waitFor(gone.setTimeout(10000))
              field.fill("bananas, crushed tomatoes")
              field.press("Enter")
              row("bananas").waitFor()
              page.getByText("Start shopping").click()
              page.locator(".sheet--open").getByText("Clark's Market", new Locator.GetByTextOptions().setExact(true)).click()
              page.getByText("At Clark's Market").waitFor()
              page.locator(".checklist-group h2", new Page.LocatorOptions().setHasText("Aisle 7")).waitFor()
              val underAisle = page.locator(".checklist-group", new Page.LocatorOptions().setHasText("Aisle 7")).locator(".checklist-name").allTextContents()
              page.waitForTimeout(500)
              row("bananas").locator("input").click()
              row("crushed tomatoes").locator("input").click()
              page.waitForTimeout(500)
              val askedLater = page.locator(".ask-bar").count()
              assertTrue(
                askedAgain == 0,
                askedLater == 0,
                numeric == "numeric",
                underAisle.toArray.toList == List("crushed tomatoes"),
                headings.toArray.toList == List("Bakery", "Dairy & Eggs", "Done"),
                sheetAisle == "7",
              )
            }
          }
        yield result
      }
    } @@ withDb,
    test("with no signal: adding and checking off show at once, wait in the Outbox, and save when it's back") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val context = Chromium.phone(browser, Some("ana@example.com"))
              val page    = context.newPage()
              page.setDefaultTimeout(8000)
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              val field = page.getByLabel("Add items")
              field.fill("bread")
              field.press("Enter")
              def row(name: String) = page.locator(".checklist-row", new Page.LocatorOptions().setHasText(name))
              row("bread").waitFor()
              page.waitForTimeout(500) // the server's answer is drawn

              context.setOffline(true)
              field.fill("olive oil")
              field.press("Enter")
              row("olive oil").waitFor()
              row("bread").locator("input").click()
              page.locator(".checklist-row--checked", new Page.LocatorOptions().setHasText("bread")).waitFor()
              page.getByText("Offline · 2 waiting").waitFor()
              page.waitForTimeout(300)
              shot(page, "m5-offline.png")

              context.setOffline(false)
              page.getByText("Offline · 2 waiting").waitFor(
                new com.microsoft.playwright.Locator.WaitForOptions().setState(com.microsoft.playwright.options.WaitForSelectorState.DETACHED)
              )
              page.waitForTimeout(500)
              // A fresh phone (nothing kept on it) sees what the server has.
              val other = Chromium.phone(browser, Some("bill@example.com")).newPage()
              other.setDefaultTimeout(8000)
              other.navigate(base)
              other.locator(".checklist-row", new Page.LocatorOptions().setHasText("olive oil")).waitFor()
              other.locator(".checklist-row--checked", new Page.LocatorOptions().setHasText("bread")).waitFor()
              val waiting = page.evaluate("localStorage.getItem('list.outbox')")
              assertTrue(waiting == null)
            }
          }
        yield result
      }
    } @@ withDb,
    test("shared from another app (Android's share sheet): pick what to add, and it lands on Groceries") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              val text = java.net.URLEncoder.encode("2 cups flour\n• eggs, milk", "UTF-8").replace("+", "%20")
              page.navigate(s"$base/share?title=Pancakes&text=$text")
              page.getByText("Shared with List").waitFor()
              page.getByText("2 cups · Pantry").waitFor() // the server's reading has come
              val toggle = (name: String) => page.locator(".share-pieces .toggle", new Page.LocatorOptions().setHasText(name))
              val pieces = page.locator(".share-pieces .toggle").count()
              toggle("milk").locator("input").click()
              page.getByText("Add 2 to Groceries").waitFor()
              page.waitForTimeout(200)
              shot(page, "m7-share.png")
              page.getByLabel("Choose list").click()
              page.locator(".sheet--open").getByText("Groceries").click()
              page.waitForTimeout(400)
              page.getByText("Add 2 to Groceries").click()
              page.getByText("2 added to Groceries").waitFor()
              val row = (name: String) => page.locator(".checklist-name", new Page.LocatorOptions().setHasText(name))
              row("flour").waitFor()
              row("eggs").waitFor()
              page.getByText("2 cups").waitFor()
              val path = page.evaluate("location.pathname")
              page.waitForTimeout(300)
              shot(page, "m7-share-added.png")
              val milk = row("milk").count()

              // Cancel adds nothing and goes back to the list.
              page.navigate(s"$base/share?text=${java.net.URLEncoder.encode("butter", "UTF-8")}")
              page.getByText("Add 1 to Groceries").waitFor()
              page.getByText("Cancel", new Page.GetByTextOptions().setExact(true)).click()
              row("flour").waitFor()
              assertTrue(pieces == 3, milk == 0, path == "/", row("butter").count() == 0)
            }
          }
        yield result
      }
    } @@ withDb,
    test("the gear opens Settings with the shopping heads-up switch, off until turned on") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          vault   = Vault(new Array[Byte](32))
          heads   = HeadsUp("test-key", Pusher(PushSubscriptions(ds, "list", vault), _ => ZIO.unit, "list"), _ => ZIO.succeed(true))
          routes <- ListApp.buildWith(ds, Some(heads), _ => ZIO.succeed(true))
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              page.locator(".settings-open").click()
              val open   = page.locator(".sheet--open")
              open.getByText("Heads-up when someone starts shopping").waitFor()
              page.waitForTimeout(400)
              shot(page, "m8-settings.png")
              open.locator(".toggle", new Locator.LocatorOptions().setHasText("Heads-up")).locator("input").isChecked()
            }
          }
        yield assertTrue(!result)
      }
    } @@ withDb,
    test("Siri & Shortcuts: a key made in Settings, shown once, adds from outside as its owner; /siri explains the Shortcut") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              page.locator(".settings-open").click()
              val sheet = page.locator(".sheet--open")
              sheet.getByText("Make a Shortcut key").click()
              val keyText = sheet.locator(".shortcut-key code")
              keyText.waitFor()
              keyText.scrollIntoViewIfNeeded()
              page.waitForTimeout(400)
              shot(page, "p1-1-settings-key.png")
              val key = keyText.textContent().trim

              // The Shortcut's request, from outside the page: no cookie, just the key.
              val client = java.net.http.HttpClient.newHttpClient()
              val req = java.net.http.HttpRequest.newBuilder(java.net.URI.create(s"$base/shortcut/add"))
                .header("Authorization", s"Bearer $key").header("Content-Type", "application/json")
                .POST(java.net.http.HttpRequest.BodyPublishers.ofString("""{"text":"Milk and eggs."}""")).build()
              val reply = client.send(req, java.net.http.HttpResponse.BodyHandlers.ofString())
              page.keyboard().press("Escape")
              page.reload()
              page.locator(".checklist-name", new Page.LocatorOptions().setHasText("eggs")).waitFor()

              page.locator(".settings-open").click()
              sheet.getByText("How to set up the Shortcut").click()
              page.locator(".list-title", new Page.LocatorOptions().setHasText("Add with Siri")).waitFor()
              page.waitForTimeout(400)
              val path = new java.net.URI(page.url()).getPath
              // Shown once: gone after a reload.
              page.reload()
              page.locator(".list-title", new Page.LocatorOptions().setHasText("Add with Siri")).waitFor()
              page.getByText("Make a new key").waitFor()
              val keyShown = page.locator(".shortcut-key code").count()
              shot(page, "p1-2-siri.png")
              Files.createDirectories(shots)
              page.screenshot(new Page.ScreenshotOptions().setPath(shots.resolve("p1-3-siri-full.png")).setFullPage(true))
              (reply.statusCode, reply.body, path, keyShown, key.startsWith("list_"))
            }
          }
        yield assertTrue(result == (200, "Added Milk and eggs to Groceries.", "/siri", 0, true))
      }
    } @@ withDb,
    test("a change written straight to the tables, as the Blood copy of this app does, shows on an open page") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              val c = ds.getConnection
              try c.createStatement.executeUpdate(
                "INSERT INTO items (id, list_id, name, key, section, added_by) VALUES ('b1', 'groceries', 'figs', 'fig', 'Produce', 'bo@example.com')")
              finally c.close()
              page.locator(".checklist-name", new Page.LocatorOptions().setHasText("figs")).waitFor()
              assertTrue(page.locator(".checklist-row").count == 1)
            }
          }
        yield result
      }
    } @@ withDb,
    test("the icon's shortcuts open with the add field focused or the store picker up, and the badge counts what's left") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              // Chromium has no badge outside an installed app: record what the page asks for.
              page.addInitScript(
                "navigator.setAppBadge = (n) => { window.__badge = n; return Promise.resolve() };" +
                  "navigator.clearAppBadge = () => { window.__badge = 0; return Promise.resolve() };"
              )
              page.navigate(s"$base/?add=1")
              page.getByText("Nothing on Groceries yet").waitFor()
              page.waitForFunction("document.activeElement && document.activeElement.getAttribute('aria-label') === 'Add items'")
              val addPath = page.evaluate("location.pathname + location.search")
              val field   = page.getByLabel("Add items")
              val many    = List("milk", "eggs", "bread", "butter", "apples", "bananas", "carrots", "onions", "rice", "beans",
                "cheese", "yogurt", "coffee", "tea", "pasta", "tomatoes", "lettuce", "chicken", "flour", "sugar")
              field.fill(many.mkString(", "))
              field.press("Enter")
              val row = (name: String) => page.locator(".checklist-name", new Page.LocatorOptions().setHasText(name))
              row("sugar").waitFor()
              page.waitForFunction("window.__badge === 20")
              page.locator(".checklist-row", new Page.LocatorOptions().setHasText("milk")).locator("input").click()
              page.waitForFunction("window.__badge === 19")
              // Once the server's sections are drawn and Undo shows, scroll to the very end.
              page.getByText("milk checked off").waitFor()
              page.locator(".checklist-group h2", new Page.LocatorOptions().setHasText("Dairy")).waitFor()
              page.waitForTimeout(300)
              page.evaluate("window.scrollTo({ top: document.documentElement.scrollHeight, behavior: 'instant' })")
              page.waitForTimeout(300)
              // The last row stays clear of the add bar (and of Undo while it shows).
              val gap = page.evaluate(
                "(() => { const rows = document.querySelectorAll('.checklist-row'); const last = rows[rows.length - 1].getBoundingClientRect();" +
                  " const bars = [...document.querySelectorAll('.add-bar, .undo-bar')].map(b => b.getBoundingClientRect().top);" +
                  " return Math.min(...bars) - last.bottom })()"
              ).toString.toDouble
              shot(page, "p5-add-bar-bottom.png")
              // A keyboard 300px tall (as Pwa.Keyboard reports it): the bar and Undo ride on top of it.
              page.evaluate("document.documentElement.style.setProperty('--keyboard-inset', '300px'); document.documentElement.setAttribute('data-keyboard', '')")
              val barBottom = page.evaluate("Math.round(document.querySelector('.add-bar').getBoundingClientRect().bottom)").toString.toDouble
              shot(page, "p5-keyboard-up.png")

              page.navigate(s"$base/?shopping=1")
              page.locator(".sheet--open").getByText("Where are you shopping?").waitFor()
              val shopPath = page.evaluate("location.pathname + location.search")
              page.waitForTimeout(400)
              shot(page, "p5-shortcut-shopping.png")
              assertTrue(addPath == "/", shopPath == "/", gap >= 0, barBottom == 844 - 300)
            }
          }
        yield result
      }
    } @@ withDb,
    test("grocery mode swipes to check off and to remove (with Undo); all-lists mode shows every list, a gift list by person and a to-do list") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              val field = page.getByLabel("Add items")
              field.fill("milk, eggs, bread, apples, 2 cups flour")
              field.press("Enter")
              def row(name: String) = page.locator(".checklist-row", new Page.LocatorOptions().setHasText(name))
              page.locator(".checklist-group h2", new Page.LocatorOptions().setHasText("Dairy")).waitFor()
              page.waitForTimeout(300)
              shot(page, "p6-1-grocery-mode.png")

              /** Drags a row sideways by `share` of its width, holding before letting go (`hold`). */
              def drag(name: String, share: Double, hold: => Unit = ()): Unit =
                val box = row(name).boundingBox()
                val y   = box.y + box.height / 2
                val x0  = box.x + box.width / 2
                page.mouse().move(x0, y)
                page.mouse().down()
                (1 to 10).foreach(i => page.mouse().move(x0 + share * box.width * i / 10, y))
                hold
                page.mouse().up()

              // Right: checked off, and it says so with Undo.
              drag("milk", 0.5)
              page.getByText("milk checked off").waitFor()
              row("milk").and(page.locator(".checklist-row--checked")).waitFor()
              // Not far enough: it springs back and nothing happens.
              drag("eggs", 0.2)
              page.waitForTimeout(400)
              val eggsChecked = row("eggs").and(page.locator(".checklist-row--checked")).count()
              // Left: removed, and Undo brings it back.
              drag("bread", -0.45, { page.waitForTimeout(100); shot(page, "p6-2-mid-swipe.png") })
              page.getByText("bread removed").waitFor()
              val gone = new Locator.WaitForOptions().setState(com.microsoft.playwright.options.WaitForSelectorState.DETACHED)
              row("bread").waitFor(gone)
              page.locator(".undo-button").click()
              row("bread").waitFor()
              // A tap still ticks.
              row("apples").locator("input").click()
              row("apples").and(page.locator(".checklist-row--checked")).waitFor()

              // Settings: Show all my lists.
              page.locator(".settings-open").click()
              val sheet = page.locator(".sheet--open")
              sheet.locator(".toggle", new Locator.LocatorOptions().setHasText("Show all my lists")).locator("input").click()
              page.keyboard().press("Escape")
              page.locator(".list-title", new Page.LocatorOptions().setHasText("Lists")).waitFor()
              page.locator(".list-card", new Page.LocatorOptions().setHasText("Groceries")).waitFor()

              // A gift list: "Ana: scarf, Ben: lego" goes under Ana and Ben.
              def newList(name: String, kind: String): Unit =
                page.locator(".add-bar").getByText("New list").click()
                page.getByLabel("List name").fill(name)
                page.locator(".sheet--open .chip", new Page.LocatorOptions().setHasText(kind)).click()
                page.getByText("Make list").click()
                page.locator(".list-title", new Page.LocatorOptions().setHasText(name)).waitFor()
              newList("Christmas", "Gifts")
              page.getByText("to put a gift under Ana").waitFor() // the hint on an empty gift list
              field.fill("Ana: scarf, Ben: lego, books")
              field.press("Enter")
              row("books").waitFor()
              page.waitForTimeout(500)
              val giftPath  = page.evaluate("location.pathname").toString
              val people    = page.locator(".checklist-group h2").allTextContents().toArray.toList
              val benGifts  = page.locator(".checklist-group", new Page.LocatorOptions().setHasText("Ben")).locator(".checklist-name").allTextContents().toArray.toList
              row("scarf").locator("input").click()
              row("scarf").getByText("Ana").waitFor() // in Done, still saying who it's for
              val peopleLeft = page.locator(".checklist-group h2").allTextContents().toArray.toList
              shot(page, "p6-4-gifts.png")
              row("scarf").locator("input").click()
              page.locator(".checklist-group h2", new Page.LocatorOptions().setHasText("Ana")).waitFor()
              page.getByLabel("Back to lists").click()

              // A to-do list: done ones fold under Done.
              newList("Weekend", "To-do")
              field.fill("Rake leaves, Call the vet, Bake cookies")
              field.press("Enter")
              row("Bake cookies").waitFor()
              page.waitForTimeout(400)
              row("Call the vet").locator("input").click()
              page.getByText("Done (1)", new Page.GetByTextOptions().setExact(true)).waitFor()
              page.waitForTimeout(400)
              shot(page, "p6-5-todo.png")
              page.getByLabel("Back to lists").click()

              page.locator(".list-card", new Page.LocatorOptions().setHasText("Weekend")).waitFor()
              page.locator(".list-card", new Page.LocatorOptions().setHasText("scarf, lego, books")).waitFor()
              val cards = page.locator(".list-card-name").allTextContents().toArray.toList
              page.waitForTimeout(300)
              shot(page, "p6-3-overview.png")
              // Remembered: a reload opens on the overview again.
              page.reload()
              page.locator(".list-card", new Page.LocatorOptions().setHasText("Weekend")).click()
              page.getByLabel("About Weekend").click()
              page.getByLabel("Rename this list").click()
              page.locator("input[aria-label='Rename this list']").fill("This weekend")
              page.waitForTimeout(400)
              shot(page, "p6-6-rename.png")
              page.keyboard().press("Enter")
              page.locator(".list-title", new Page.LocatorOptions().setHasText("This weekend")).waitFor()
              assertTrue(
                eggsChecked == 0,
                giftPath.startsWith("/lists/"),
                people == List("Ana", "Ben"), peopleLeft == List("Ben", "Done"), benGifts == List("lego", "books"),
                cards == List("Groceries", "Christmas", "Weekend"),
              )
            }
          }
        yield result
      }
    } @@ withDb,
    test("checking off bursts, by tap, swipe or keyboard; unchecking, loading and someone else's check don't") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              Chromium.countBursts(page)
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              def row(p: Page, name: String) = p.locator(".checklist-row", new Page.LocatorOptions().setHasText(name))
              def ticked(p: Page, name: String, on: Boolean = true) =
                row(p, name).and(p.locator(if on then ".checklist-row--checked" else ".checklist-row:not(.checklist-row--checked)")).waitFor()
              val field = page.getByLabel("Add items")
              field.fill("milk, eggs, bread, apples")
              field.press("Enter")
              page.locator(".checklist-group h2", new Page.LocatorOptions().setHasText("Dairy")).waitFor()
              page.waitForTimeout(400)

              // The dots start at the checkbox, over the page, and are gone soon after.
              val box = row(page, "milk").locator("input").boundingBox()
              row(page, "milk").locator("input").click()
              val dots = page.locator(".burst-dots--page").boundingBox()
              page.waitForTimeout(120)
              shot(page, "burst-tap.png")
              ticked(page, "milk")
              val tap = Chromium.bursts(page)
              page.waitForTimeout(600)
              val left = page.locator(".burst-dots--page").count()
              row(page, "milk").locator("input").click()
              ticked(page, "milk", on = false)
              val untap = Chromium.bursts(page)

              Chromium.swipe(page, row(page, "eggs"), 0.5)
              ticked(page, "eggs")
              val swiped = Chromium.bursts(page)
              Chromium.swipe(page, row(page, "eggs"), 0.5)
              ticked(page, "eggs", on = false)
              row(page, "bread").locator("input").focus()
              page.keyboard().press("Space")
              ticked(page, "bread")
              val keyed = Chromium.bursts(page)
              val pops  = Chromium.pops(page) // one a burst, from the very first tap

              // Someone else's check arrives live, then a fresh load: no bursts.
              val bill = Chromium.phone(browser, Some("bill@example.com")).newPage()
              bill.setDefaultTimeout(8000)
              bill.navigate(base)
              row(bill, "apples").locator("input").click()
              ticked(page, "apples")
              val live = Chromium.bursts(page)
              page.reload()
              ticked(page, "apples")
              val loaded = Chromium.bursts(page)

              page.emulateMedia(new Page.EmulateMediaOptions().setReducedMotion(com.microsoft.playwright.options.ReducedMotion.REDUCE))
              row(page, "milk").locator("input").click()
              ticked(page, "milk")
              val still = Chromium.bursts(page)
              page.waitForTimeout(100)
              val stillPops = Chromium.pops(page) // no dots, but it still pops

              // Sound effects off: silent, after a reload too.
              page.getByLabel("Settings").first().click()
              val sound = page.locator(".sheet--open .toggle", new Page.LocatorOptions().setHasText("Sound effects")).locator("input")
              val onAtFirst = sound.isChecked
              page.waitForTimeout(400)
              shot(page, "settings-sound.png")
              sound.click()
              page.keyboard().press("Escape")
              page.reload()
              ticked(page, "milk")
              row(page, "eggs").locator("input").click()
              ticked(page, "eggs")
              page.waitForTimeout(400)
              val mutedPops = Chromium.pops(page)
              assertTrue(
                math.abs(dots.x - (box.x + box.width / 2)) < 2, math.abs(dots.y - (box.y + box.height / 2)) < 2, left == 0,
                tap == 1, untap == 1, swiped == 2, keyed == 3, live == 3, loaded == 0, still == 0,
                pops == 3, stillPops == 1, onAtFirst, mutedPops == 0,
              )
            }
          }
        yield result
      }
    } @@ withDb,
    test("a failed request updates the app only when a newer release is out, not while the first one is being saved") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          seen   <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              /** Whether the page says it's updating, with a worker installing (over an `active` one or not). */
              def updating(active: String): Boolean =
                val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
                page.setDefaultTimeout(8000)
                page.addInitScript(
                  s"const reg = { installing: new EventTarget(), waiting: null, active: $active, addEventListener() {}, update: () => Promise.resolve() };" +
                    " navigator.serviceWorker.register = () => Promise.resolve(reg)"
                )
                page.navigate(base)
                page.getByText("Nothing on Groceries yet").waitFor()
                page.evaluate("fetch('/api/no-such-thing').then(() => new Promise(done => setTimeout(done, 200)))")
                page.locator(".pwa-catching-up").count() > 0
              (updating("null"), updating("{}"))
            }
          }
        yield assertTrue(seen == (false, true))
      }
    } @@ withDb,
    test("an add from outside the page (a Shortcut, Feasts, Claude) shows up live, without a reload") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page   = Chromium.phone(browser, Some("ana@example.com")).newPage()
              val frames = new java.util.concurrent.CopyOnWriteArrayList[String]()
              page.onWebSocket(ws => ws.onFrameReceived(f => frames.add(Option(f.text()).getOrElse(""))))
              page.setDefaultTimeout(8000)
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              page.waitForCondition(() => !frames.isEmpty, new Page.WaitForConditionOptions().setTimeout(8000))
              page.locator(".settings-open").click()
              val sheet = page.locator(".sheet--open")
              sheet.getByText("Make a Shortcut key").click()
              val key = sheet.locator(".shortcut-key code").textContent().trim
              page.keyboard().press("Escape")
              val client = java.net.http.HttpClient.newHttpClient()
              val req = java.net.http.HttpRequest.newBuilder(java.net.URI.create(s"$base/shortcut/add"))
                .header("Authorization", s"Bearer $key").header("Content-Type", "application/json")
                .POST(java.net.http.HttpRequest.BodyPublishers.ofString("""{"text":"pickles"}""")).build()
              val status = client.send(req, java.net.http.HttpResponse.BodyHandlers.ofString()).statusCode
              // No reload: the live message brings it.
              page.locator(".checklist-name", new Page.LocatorOptions().setHasText("pickles")).waitFor()
              assertTrue(status == 200)
            }
          }
        yield result
      }
    } @@ withDb,
    test("last-minute adds reach the shopper: over a connection that died silently, a lost request, and a write in flight") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val shopper = Chromium.phone(browser, Some("ana@example.com")).newPage()
              val home    = Chromium.phone(browser, Some("bill@example.com")).newPage()
              List(shopper, home).foreach(_.setDefaultTimeout(8000))
              def row(p: Page, name: String) = p.locator(".checklist-row", new Page.LocatorOptions().setHasText(name))
              def add(name: String): Unit =
                home.getByLabel("Add items").fill(name)
                home.getByLabel("Add items").press("Enter")
                row(home, name).waitFor()
              Chromium.severable(shopper)
              Chromium.countBursts(shopper)
              shopper.navigate(base)
              home.navigate(base)
              shopper.getByText("Nothing on Groceries yet").waitFor()
              home.getByText("Nothing on Groceries yet").waitFor()
              shopper.waitForTimeout(700)
              val started = java.lang.System.nanoTime()
              add("milk")
              row(shopper, "milk").waitFor()
              val tookMs = (java.lang.System.nanoTime() - started) / 1000000

              // The request a live update asks for is lost: it's asked again.
              var lost = 0
              val view = java.util.regex.Pattern.compile(".*/api/lists/groceries$")
              shopper.route(view, r => if lost == 0 then { lost += 1; r.abort() } else r.resume())
              add("bread")
              row(shopper, "bread").waitFor()
              shopper.unroute(view)

              // The shopper's own check-off is answered with the list from before the add, after the add.
              var held = Option.empty[(com.microsoft.playwright.Route, com.microsoft.playwright.APIResponse)]
              shopper.route(java.util.regex.Pattern.compile(".*/check$"), r => held = Some(r -> r.fetch()))
              row(shopper, "milk").locator("input").click()
              shopper.waitForCondition(() => held.isDefined)
              add("eggs")
              shopper.waitForTimeout(500) // the live update comes while the write is still out
              held.foreach((r, answer) => r.fulfill(new com.microsoft.playwright.Route.FulfillOptions().setResponse(answer)))
              row(shopper, "eggs").waitFor()
              // No trip yet, so nothing was announced.
              val quietBefore = shopper.locator(".toast.show").count()

              // Shopping: what someone else adds is said, with a pop; what the shopper adds isn't.
              shopper.getByText("Start shopping").click()
              shopper.getByLabel("Another store").fill("Clark's Market")
              shopper.getByText("Go", new Page.GetByTextOptions().setExact(true)).click()
              shopper.getByText("At Clark's Market").waitFor()
              shopper.waitForTimeout(600)
              val popsBefore = Chromium.pops(shopper)
              shopper.getByLabel("Add items").fill("gum")
              shopper.getByLabel("Add items").press("Enter")
              row(home, "gum").waitFor()
              shopper.waitForTimeout(500)
              val ownSaid = shopper.locator(".toast.show").count()
              add("butter")
              shopper.getByText("Bill added butter").waitFor()
              add("jam")
              shopper.getByText("Bill added butter and jam").waitFor()
              shopper.waitForTimeout(300)
              shot(shopper, "added-during-trip.png")
              val popped = Chromium.pops(shopper) - popsBefore

              // The connection dies without closing: silence gives it away, and it catches up.
              Chromium.sever(shopper, blocked = true)
              add("coffee")
              shopper.waitForTimeout(1500)
              val unseen = row(shopper, "coffee").count()
              // Until it's back, it says others' changes may be missing.
              val note = shopper.getByText("Reconnecting")
              note.waitFor(new Locator.WaitForOptions().setTimeout(40000))
              shot(shopper, "reconnecting.png")
              Chromium.unblock(shopper)
              row(shopper, "coffee").waitFor(new Locator.WaitForOptions().setTimeout(20000))
              shopper.getByText("Bill added coffee").waitFor() // said late rather than never
              note.waitFor(new Locator.WaitForOptions().setState(com.microsoft.playwright.options.WaitForSelectorState.DETACHED))
              assertTrue(tookMs < 2000, lost == 1, unseen == 0, quietBefore == 0, ownSaid == 0, popped == 2)
            }
          }
        yield result
      }
    } @@ withDb,
    test("store awareness: I'm at this store, the nearest one picked when location is allowed, ?shopping=<store>, screen kept on") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(ListApp.Schema)
          routes <- ListApp.build(ds)
          base   <- LocalServer.serve(routes)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val context = Chromium.phone(browser, Some("ana@example.com"))
              context.grantPermissions(java.util.List.of("geolocation"))
              def at(lat: Double, lng: Double) = context.setGeolocation(new com.microsoft.playwright.options.Geolocation(lat, lng).setAccuracy(15))
              val (clarksLat, clarksLng) = (39.7392, -104.9903)
              at(clarksLat, clarksLng)
              val page = context.newPage()
              page.setDefaultTimeout(8000)
              // Headless Chromium has no screen to keep on: count the locks the page holds.
              page.addInitScript(
                "window.__wake = 0; Object.defineProperty(navigator, 'wakeLock', { value: { request: () => {" +
                  " window.__wake++; const s = { released: false, release() { if (!s.released) { s.released = true; window.__wake-- } return Promise.resolve() } };" +
                  " return Promise.resolve(s) } } });"
              )
              page.navigate(base)
              page.getByText("Nothing on Groceries yet").waitFor()
              val field = page.getByLabel("Add items")
              field.fill("milk"); field.press("Enter")
              def row(name: String) = page.locator(".checklist-row", new Page.LocatorOptions().setHasText(name))
              row("milk").waitFor()
              val sheet = page.locator(".sheet--open")
              def atClarks = page.getByText("At Clark's Market")

              // First time at Clark's: nothing saved, so nothing is picked.
              page.getByText("Start shopping").click()
              sheet.getByText("Where are you shopping?").waitFor()
              page.waitForTimeout(800)
              val pickedFirst = page.locator(".store-nearby").count()
              page.getByLabel("Another store").fill("Clark's Market")
              page.getByText("Go", new Page.GetByTextOptions().setExact(true)).click()
              atClarks.waitFor()
              page.waitForFunction("window.__wake === 1")
              // While shopping: I'm at this store saves where Clark's is.
              atClarks.click()
              sheet.getByText("I'm at this store").click()
              page.getByText("Saved where Clark's Market is").waitFor()
              sheet.getByText("Update this store's spot").waitFor()
              page.waitForTimeout(400)
              shot(page, "p7-1-im-here.png")
              page.keyboard().press("Escape")
              row("milk").locator("input").click()
              page.getByText("Done shopping (1)").click()
              page.getByText("1 item put away").waitFor()
              page.waitForFunction("window.__wake === 0")
              field.fill("bread"); field.press("Enter")
              row("bread").waitFor()

              // Across town: nothing within reach, so the picker is as it always was.
              at(39.80, -105.10)
              page.getByText("Start shopping").click()
              sheet.getByText("Where are you shopping?").waitFor()
              page.waitForTimeout(1500)
              val pickedFar = page.locator(".store-nearby").count()
              shot(page, "p7-2-elsewhere.png")
              page.keyboard().press("Escape")
              page.waitForTimeout(400)

              // In Clark's car park (~30 m off): Clark's is ready, one tap to start.
              at(clarksLat + 0.00025, clarksLng + 0.0001)
              page.getByText("Start shopping").click()
              val near = page.locator(".store-nearby", new Page.LocatorOptions().setHasText("Clark's Market"))
              near.waitFor()
              val why = near.locator(".hint").textContent()
              page.waitForTimeout(400)
              shot(page, "p7-3-nearest.png")
              near.getByLabel("Start at Clark's Market").click()
              atClarks.waitFor()
              page.waitForFunction("window.__wake === 1")
              row("bread").locator("input").click()
              page.getByText("Done shopping (1)").click()
              page.getByText("1 item put away").waitFor()
              page.waitForTimeout(1000)
              val breadLeft = row("bread").count()

              // An arrival automation's link: that store, ready to confirm; nothing started.
              page.navigate(s"$base/?shopping=clark's%20market")
              val named = page.locator(".store-nearby", new Page.LocatorOptions().setHasText("Clark's Market"))
              named.waitFor()
              val namedWhy = named.locator(".hint").textContent()
              val path     = page.evaluate("location.pathname + location.search").toString
              val started  = atClarks.count()
              page.waitForTimeout(400)
              shot(page, "p7-4-arrival-link.png")
              assertTrue(
                pickedFirst == 0, pickedFar == 0, breadLeft == 0,
                why.matches("About \\d+ m away"),
                namedWhy == "From your arrival Shortcut", path == "/", started == 0,
              )
            }
          }
        yield result
      }
    } @@ withDb,
  ) @@ TestAspect.withLiveClock
