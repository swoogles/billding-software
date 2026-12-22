package com.billding.help

import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.AppContext
import com.billding.platform.push.Vault
import com.billding.platform.testkit.{Chromium, LocalServer}
import com.microsoft.playwright.Page
import java.nio.file.Paths
import com.microsoft.playwright.options.FilePayload
import java.util.Base64
import zio.*
import zio.http.*
import zio.test.*

object HelpE2eSpec extends ZIOSpecDefault:
  private def withPhone(run: (Page, String) => TestResult) =
    ZIO.scoped {
      for
        ds <- TestDatabase.pool(HelpApp.Schema)
        // The app checks requests' Origin against its own address, so it's built knowing it.
        base <- LocalServer.serveAt(base => HelpApp.build(ds, Vault(new Array[Byte](32)), AppContext(base)))
        result <- ZIO.attemptBlocking {
          Chromium.use { browser =>
            val page = Chromium.phone(browser, Some("example@example.com")).newPage()
            page.setDefaultTimeout(6000)
            run(page, base)
          }
        }
      yield result
    }

  def spec = suite("Help on a phone")(
    test("All apps is visible in the narrow header and Sign out stays in Settings") {
      withPhone { (page, base) =>
        page.setViewportSize(320, 568)
        page.navigate(base)
        val link = page.locator("header a[href='/auth/apps']")
        link.waitFor()
        def fits = page.locator("header").evaluate("bar => bar.scrollWidth <= bar.clientWidth") == true
        page.waitForFunction("() => document.querySelector('.all-apps img')?.naturalWidth > 0")
        val visible = link.getAttribute("aria-label") == "All apps" && link.innerText().isEmpty && fits
        link.evaluate("""a => a.insertAdjacentHTML('beforebegin', '<button class="update-app">Update app</button>')""")
        val withUpdate = fits
        page.locator(".settings-open").click()
        page.locator(".settings").getByText("Sign out").waitFor()
        assertTrue(visible, withUpdate, page.locator("a[href='/auth/apps']").count() == 1)
      }
    },
    test("choose one phone number, review it and save only the edited friend") {
      withPhone { (page, base) =>
        page.navigate(base)
        page.locator(".choice").first().waitFor()
        page.evaluate("""() => {
          const contacts = {select: async (fields, options) => {
            if (fields.join(',') !== 'name,tel' || options.multiple !== false) throw Error('unexpected request')
            if (window.selection === null) throw new DOMException('Blocked', 'SecurityError')
            return window.selection
          }}
          Object.defineProperty(navigator, 'contacts', {value: contacts})
        }""")
        page.locator(".settings-open").click()
        page.getByText("Add a friend").click()
        val pick = page.getByText("Choose from contacts")
        val name = page.getByLabel("Name")
        val phone = page.getByLabel("Phone number")
        page.evaluate("window.selection = [{name: ['Taylor'], tel: ['2025550111']}]")
        pick.click()
        val single = name.inputValue() == "Taylor" && phone.inputValue() == "2025550111"
        page.evaluate("window.selection = []")
        pick.click()
        val cancelled = name.inputValue() == "Taylor" && phone.inputValue() == "2025550111"
        page.evaluate("window.selection = null")
        pick.click()
        page.getByText("Couldn’t open contacts. Enter the details below.").waitFor()
        val denied = name.inputValue() == "Taylor" && phone.inputValue() == "2025550111"
        page.evaluate("window.selection = [{name: ['Pat']}]")
        pick.click()
        val missing = name.inputValue() == "Pat" && phone.inputValue().isEmpty
        page.evaluate("window.selection = [{name: ['Alex'], tel: ['2025550123', '+1 (202) 555‑0142']}]")
        pick.click()
        page.getByText("+1 (202) 555‑0142").click()
        val picked = name.inputValue() == "Alex" && phone.inputValue() == "+1 (202) 555‑0142"
        name.fill("Alex B")
        page.getByText("Save friend").click()
        page.getByText("Alex B").waitFor()
        page.reload()
        page.locator(".choice").first().waitFor()
        page.locator(".bottom-tab-create").click()
        page.locator(".sheet--open").getByText("Call a friend").click()
        val link = page.locator("a[href^='tel:']")
        val saved = link.getAttribute("href") == "tel:+12025550142" && link.innerText() == "Alex B"
        assertTrue(single, cancelled, denied, missing, picked, saved)
      }
    },
    test("two taps, a personal card, manual contacts, reminder, word editing and undo") {
      withPhone { (page, base) =>
        def tap(label: String) = page.locator("text=\"" + label + "\"").first().click()
        def shot(name: String) =
          page.screenshot(new Page.ScreenshotOptions().setPath(Paths.get("test-output", name + ".png")))
        def gear() = page.locator(".settings-open").click()
        def plus() = page.locator(".bottom-tab-create").click()
        page.navigate(base)
        page.locator(".choice").first().waitFor()
        shot("start")
        val four = page.locator(".choice").count()
        plus()
        tap("Write a card")
        page.locator("textarea").fill("Make a cup of tea.")
        page.locator("select").selectOption("1")
        tap("Save card")
        page.getByText("Make a cup of tea.").waitFor()
        tap("Check in")
        page.locator(".choice").nth(1).click()
        shot("words")
        val six = page.locator(".choice").count()
        val worried = page.locator(".choice").first().innerText().trim
        page.locator(".choice").first().click()
        page.locator(".answer .quote").getByText("Make a cup of tea.").waitFor()
        // The word ripples when it's saved, and not again when the screen is redrawn for the note.
        val rippled = page.locator(".ripple h1").count() == 1
        page.locator(".reflect textarea").fill("Too many tabs open.")
        tap("Keep note")
        page.getByText("Kept with this check-in.").waitFor()
        val once = page.locator(".ripple").count() == 0 && page.locator(".answer h1").count() == 1
        shot("saved")
        tap("Done")
        gear()
        tap("Add a friend")
        val manual = page.getByText("Choose from contacts").count() == 0
        page.getByLabel("Name").fill("Sam")
        page.getByLabel("Phone number").fill("+1 (202) 555-0134")
        tap("Save friend")
        page.getByText("Sam").waitFor()
        tap("Reminder time")
        page.locator("input[type=time]").fill("09:15")
        tap("Only while Help is open")
        page.locator(".sheet--open").last().waitFor(new com.microsoft.playwright.Locator.WaitForOptions()
          .setState(com.microsoft.playwright.options.WaitForSelectorState.HIDDEN))
        page.reload()
        page.locator(".choice").first().waitFor()
        plus()
        page.locator(".sheet--open").getByText("Call a friend").click()
        val tel = page.locator("a[href^='tel:']").getAttribute("href")
        page.locator(".sheet--open .sheet-close").click()
        gear()
        page.getByText("09:15").waitFor()
        page.locator(".word-groups button").first().click()
        page.getByLabel("Word 1").fill("Content")
        tap("Save words")
        page.locator(".choice").first().click()
        tap("My own word")
        page.getByLabel("Your word").fill("Fizzy")
        page.locator(".own-word").getByText("Save").click()
        page.locator(".answer h1").getByText("Fizzy").waitFor()
        tap("Undo check-in")
        page.locator(".choice").first().waitFor()
        tap("History")
        page.locator("main strong").first().waitFor()
        val history = page.locator("main").innerText()
        tap("Files")
        tap("Upload a PDF")
        page.locator("input[type=file]").setInputFiles(new FilePayload("demo.pdf", "application/pdf", Base64.getDecoder.decode(HelpSpec.pdf())))
        tap("Upload")
        tap("A short sample sentence.")
        tap("Save card")
        page.locator("main [aria-label='demo.pdf']").waitFor()
        tap("Files")
        tap("Add highlight")
        tap("Another sample sentence.")
        tap("Save card")
        page.locator("main [aria-label='demo.pdf']").nth(1).waitFor()
        page.navigate(base + "/#daily")
        page.locator(".daily").waitFor()
        tap("Dismiss")
        page.setViewportSize(320, 568)
        tap("Check in")
        page.locator(".choice").first().waitFor()
        val fits = page.evaluate("document.body.scrollWidth <= innerWidth && document.querySelector('.choices').getBoundingClientRect().bottom < document.querySelector('nav').getBoundingClientRect().top")
        shot("small")
        // Two cards suit this one: a swipe shows the other, and the button goes back round.
        page.locator(".choice").first().click()
        page.locator(".choice").first().click()
        val card = page.locator(".swipe-card .quote")
        card.waitFor()
        page.waitForTimeout(1500) // the ripple brings it in
        val first = card.innerText()
        shot("suggested")
        Chromium.swipe(page, card, -0.45)
        page.waitForFunction("was => document.querySelector('.swipe-card .quote').innerText !== was", first)
        tap("Another card")
        page.waitForFunction("was => document.querySelector('.swipe-card .quote').innerText === was", first)
        assertTrue(rippled, once, manual, four == 4, tel == "tel:+12025550134", six == 6, history.contains(worried), history.contains("Too many tabs open."), !history.contains("Fizzy"), fits == true)
      }
    },
  ) @@ TestAspect.withLiveClock @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore)
