package com.billding.feasts

import com.billding.cookbook.Ingredient
import com.billding.list.{Groceries, ListApi, ListApp, ListStore}
import com.billding.list.Api.{Changed, GroceriesId}
import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.LiveUpdates
import com.billding.platform.testkit.{Chromium, LocalServer}
import com.billding.platform.testkit.Calls.call
import com.microsoft.playwright.Page
import com.microsoft.playwright.options.FilePayload
import zio.*
import zio.http.Method
import zio.json.*
import zio.test.*

import java.nio.file.{Files, Path, Paths}

/** A recipe's groceries onto List's Groceries from a phone, through the real server: the toggles,
  * Add N to Groceries, On Groceries ✓, and Remove with Undo.
  */
object FeastsE2eSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  /** Screenshots go to the repo's test-output/list/ (not committed), with List's. */
  private val shots: Path =
    val root = Iterator.iterate(Paths.get("").toAbsolutePath)(_.getParent).takeWhile(_ != null).find(p => Files.exists(p.resolve("build.sbt")) && Files.exists(p.resolve("apps")))
    root.getOrElse(Paths.get("")).resolve("test-output/list")

  private def shot(page: Page, name: String): Unit =
    Files.createDirectories(shots)
    page.screenshot(new Page.ScreenshotOptions().setPath(shots.resolve(name)))

  /** A see-through picture. */
  private def png(width: Int, height: Int): Array[Byte] =
    val out = java.io.ByteArrayOutputStream()
    javax.imageio.ImageIO.write(java.awt.image.BufferedImage(width, height, java.awt.image.BufferedImage.TYPE_INT_ARGB), "png", out)
    out.toByteArray

  private val lasagna = RecipeDraft(
    "Lasagna",
    servings = Some(6),
    ingredients = List(
      Ingredient("i1", "lasagna noodles", Some(12)),
      Ingredient("i2", "ricotta", Some(15), Some("oz")),
      Ingredient("i3", "yellow onion", Some(1), prep = Some("diced")),
      Ingredient("i4", "crushed tomatoes", Some(28), Some("oz")),
      Ingredient("i5", "salt", onList = false),
    ),
    steps = List(Step("s1", "Layer and bake.")),
  )

  def spec = suite("Feasts on a phone")(
    test("toggles, Add N to Groceries, On Groceries ✓, Remove with Undo") {
      ZIO.scoped {
        for
          fds    <- TestDatabase.pool("feasts")
          lds    <- TestDatabase.pool(ListApp.Schema)
          store   = ListStore(lds)
          live   <- LiveUpdates.make[String, Changed]
          routes  = Api(RecipeStore(fds), None, ZIO.some(Groceries(store, live))).routes
          made   <- call(routes, Method.POST, "/api/recipes", Some("ana@example.com"), lasagna.toJson)
          id      = made._2.fromJson[Recipe].toOption.get.id
          base   <- LocalServer.serve(routes)
          list   <- LocalServer.serve(ListApi(store, live).routes)
          seen   <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              Chromium.countBursts(page)
              // From the recipes: a swipe right puts its usual items on Groceries, and stays here.
              page.navigate(base)
              val card = page.locator(".swipe-card")
              card.waitFor()
              val taught = card.getAttribute("class").contains("swipe-hint")
              Chromium.swipe(page, card, 0.45)
              page.getByText("4 items for Lasagna on Groceries").waitFor()
              val swiped = Chromium.bursts(page) == 1 && page.url.stripSuffix("/") == base.stripSuffix("/")
              page.waitForTimeout(400) // it springs back
              Chromium.swipe(page, card, 0.45)
              page.getByText("Lasagna is already on Groceries.").waitFor()
              shot(page, "m4-0-swiped.png")
              page.locator(".undo-button").click()
              // Swiped once, so it no longer wiggles; and a tap still opens it.
              page.reload()
              card.waitFor()
              val learned = !card.getAttribute("class").contains("swipe-hint")
              card.click()
              page.waitForURL(s"**/recipes/$id")
              page.navigate(s"$base/recipes/$id#groceries")
              page.reload()
              page.getByText("Add 4 to Groceries").waitFor()
              page.locator(".toggle", new Page.LocatorOptions().setHasText("yellow onion")).click()
              page.getByText("Add 3 to Groceries").waitFor()
              page.waitForTimeout(300)
              shot(page, "m4-1-toggles.png")
              page.getByText("Add 3 to Groceries").click()
              page.getByText("On Groceries ✓").waitFor()
              val burst = Chromium.bursts(page)
              val count = page.locator(".groceries-on").textContent()
              shot(page, "m4-2-on-groceries.png")
              page.getByText("Remove Lasagna's items").click()
              page.getByText("Lasagna's items removed").waitFor()
              // Back to the toggles, as they were set.
              page.getByText("Add 3 to Groceries").waitFor()
              shot(page, "m4-3-removed-undo.png")
              page.locator(".undo-button").click()
              page.getByText("On Groceries ✓").waitFor()

              // On List: the row names the recipe, and its Sheet removes the recipe's items.
              page.navigate(list)
              page.getByText("15 oz · Lasagna").waitFor()
              page.getByLabel("Edit: ricotta").click()
              page.locator(".sheet--open").getByText("Remove Lasagna's items").waitFor()
              page.waitForTimeout(400)
              shot(page, "m4-4-list-sheet.png")
              page.locator(".sheet--open").getByText("Remove Lasagna's items").click()
              page.getByText("Lasagna's items removed").waitFor()
              page.getByText("Nothing on Groceries yet").waitFor()
              page.locator(".undo-button").click()
              page.getByText("15 oz · Lasagna").waitFor()
              (count, burst, List(taught, swiped, learned))
            }
          }
          rows <- store.view(GroceriesId, "bill@example.com").map(_.toList.flatMap(_.sections.flatMap(_.rows)).map(_.name).toSet)
        yield assertTrue(
          seen._1.contains("3 items"),
          seen._2 == 1,
          seen._3 == List(true, true, true),
          rows == Set("lasagna noodles", "ricotta", "crushed tomatoes"),
        )
      }
    } @@ withDb,
    test("a photo to import goes as a smaller JPEG, a PDF as it is, and a file that's no picture is refused") {
      ZIO.scoped {
        for
          fds  <- TestDatabase.pool("feasts")
          base <- LocalServer.serve(Api(RecipeStore(fds), None).routes)
          seen <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              var sent = ""
              page.route("**/api/import", route => {
                sent = route.request.postData
                route.fulfill(new com.microsoft.playwright.Route.FulfillOptions().setStatus(400).setContentType("application/json").setBody("""{"error":"Stopped here"}"""))
              })
              def choose(files: FilePayload*): Unit =
                page.navigate(s"$base/recipes/new")
                page.locator("input[type=file]").setInputFiles(files.toArray)
              choose(FilePayload("page.png", "image/png", png(3000, 1000)), FilePayload("recipe.pdf", "application/pdf", "%PDF-1.4 hi".getBytes))
              page.getByText("Import 2 pages").click()
              page.getByText("Stopped here").waitFor()
              choose(FilePayload("notes.png", "image/png", "not a picture".getBytes))
              page.getByText("Import photo").click()
              page.getByText("Could not open notes.png").waitFor()
              sent
            }
          }
          photos = seen.fromJson[Map[String, List[Map[String, String]]]].toOption.get("photos")
          bytes  = photos.map(p => java.util.Base64.getDecoder.decode(p("data")))
          image  = javax.imageio.ImageIO.read(java.io.ByteArrayInputStream(bytes.head))
        yield assertTrue(
          photos.map(_("mediaType")) == List("image/jpeg", "application/pdf"),
          (image.getWidth, image.getHeight) == (1568, 523),
          (image.getRGB(5, 5) & 0xff) > 250, // see-through became white
          String(bytes(1)) == "%PDF-1.4 hi",
        )
      }
    } @@ withDb,
  ) @@ TestAspect.withLiveClock
