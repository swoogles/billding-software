package com.billding.feasts

import com.billding.cookbook.Ingredient
import com.billding.list.{Groceries, ListApi, ListApp, ListStore}
import com.billding.list.Api.{Changed, GroceriesId}
import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.LiveUpdates
import com.billding.platform.testkit.{Chromium, LocalServer}
import com.billding.platform.testkit.Calls.call
import com.microsoft.playwright.Page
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
              page.navigate(s"$base/recipes/$id#groceries")
              page.getByText("Add 4 to Groceries").waitFor()
              page.locator(".toggle", new Page.LocatorOptions().setHasText("yellow onion")).click()
              page.getByText("Add 3 to Groceries").waitFor()
              page.waitForTimeout(300)
              shot(page, "m4-1-toggles.png")
              page.getByText("Add 3 to Groceries").click()
              page.getByText("On Groceries ✓").waitFor()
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
              count
            }
          }
          rows <- store.view(GroceriesId, "bill@example.com").map(_.toList.flatMap(_.sections.flatMap(_.rows)).map(_.name).toSet)
        yield assertTrue(
          seen.contains("3 items"),
          rows == Set("lasagna noodles", "ricotta", "crushed tomatoes"),
        )
      }
    } @@ withDb,
  ) @@ TestAspect.withLiveClock
