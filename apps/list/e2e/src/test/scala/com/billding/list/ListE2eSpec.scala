package com.billding.list

import com.billding.platform.db.TestDatabase
import com.billding.platform.testkit.{Chromium, LocalServer}
import com.microsoft.playwright.Page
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
              page.locator(".checklist-row--checked").waitFor()
              page.getByText("Start shopping").click()
              page.getByLabel("Another store").fill("Clark's Market")
              page.getByText("Go", new Page.GetByTextOptions().setExact(true)).click()
              page.getByText("At Clark's Market").waitFor()
              page.waitForTimeout(400) // the sheet slides away
              shot(page, "m3-3-shopping.png")

              page.getByText("Done shopping (1)").click()
              page.getByText("1 item put away").waitFor()
              page.locator(".checklist-name", new Page.LocatorOptions().setHasText("milk")).waitFor(
                new com.microsoft.playwright.Locator.WaitForOptions().setState(com.microsoft.playwright.options.WaitForSelectorState.DETACHED)
              )
              shot(page, "m3-4-done.png")
              page.locator(".undo-button").click()
              page.locator(".checklist-row--checked", new Page.LocatorOptions().setHasText("milk")).waitFor()
              page.getByLabel("Switch list").click()
              page.getByLabel("New list").waitFor()
              page.waitForTimeout(400)
              shot(page, "m3-5-lists.png")

              assertTrue(
                flourRows == 1,
                headings.toArray.toList == List("Produce", "Dairy & Eggs", "Pantry"),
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
  ) @@ TestAspect.withLiveClock
