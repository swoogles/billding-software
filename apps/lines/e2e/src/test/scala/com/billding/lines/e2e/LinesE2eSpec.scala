package com.billding.lines.e2e

import com.billding.lines.*
import com.billding.platform.db.TestDatabase
import com.microsoft.playwright.{Browser, BrowserContext, Page, Playwright}
import com.microsoft.playwright.options.WaitForSelectorState
import zio.*
import zio.http.*
import zio.test.*

import java.nio.file.{Files, Paths}
import scala.jdk.CollectionConverters.*

/** Learn your lines in a real browser, through the real routes and a throwaway database: anyone
  * practices a public play (and again with no network); someone signed in adds and practices
  * their own script. The gate isn't here, so a signed-in browser carries the header it would add.
  * Screenshots in apps/lines/e2e/screenshots/.
  */
object LinesE2eSpec extends ZIOSpecDefault:
  private val shots = Paths.get("screenshots")

  private def serve(routes: Routes[Any, Response]): ZIO[Scope, Throwable, Int] =
    for
      bound <- Promise.make[Throwable, Int]
      _     <- (Server.install(routes).flatMap(bound.succeed) *> ZIO.never)
                 .provide(Server.defaultWith(_.binding("127.0.0.1", 0)))
                 .tapError(bound.fail(_))
                 .forkScoped
      port  <- bound.await
    yield port

  private def context(browser: Browser, email: Option[String]): BrowserContext =
    val options = new Browser.NewContextOptions().setViewportSize(390, 844)
    browser.newContext(email.fold(options)(e => options.setExtraHTTPHeaders(Map("X-Billding-Email" -> e).asJava)))

  private def shot(page: Page, name: String): Unit =
    Files.createDirectories(shots)
    page.screenshot(new Page.ScreenshotOptions().setPath(shots.resolve(name)))

  private def withBrowser[A](body: (Browser, String) => A): ZIO[Any, Throwable, A] =
    ZIO.scoped(
      for
        ds   <- TestDatabase.pool(LinesApp.Schema)
        port <- serve(Api(ScriptStore(ds)).routes)
        out  <- ZIO.attemptBlocking {
                  val pw = Playwright.create()
                  try body(pw.chromium().launch(), s"http://127.0.0.1:$port") finally pw.close()
                }
      yield out
    )

  def spec = suite("Learn your lines in a browser")(
    test("anyone picks a play and a part, practices first letters in one scene, and it works offline") {
      withBrowser { (browser, base) =>
        val page = context(browser, None).newPage()
        page.navigate(base)
        val signInOffered = page.getByText("Sign in").first().isVisible
        page.getByText("Hamlet").first().click()
        page.locator("#as").selectOption("HAMLET")
        page.getByText("First letter of each word").click()
        val thirdActFirstScene = page.locator("#section-from option").allTextContents().asScala.indexOf("ACT III · SCENE I") - 1
        page.locator("#section-from").selectOption(thirdActFirstScene.toString)
        page.locator("#section-to").selectOption(thirdActFirstScene.toString)
        page.locator(".speech.mine").first().waitFor()
        val url        = page.url()
        val hidden     = page.locator(".speech.mine .word.hidden").count()
        val hint       = page.locator(".speech.mine .word.hidden").first().getAttribute("data-hint")
        val actOneGone = page.getByText("Who's there?").count() == 0
        val toBe       = page.locator(".speech.mine .word.hidden[data-hint='T']").count() > 0
        page.locator(".speech.mine .word.hidden").first().click()
        val revealed   = page.locator(".word.revealed").count() == 1
        // « ‹ › »: hop through Hamlet's lines in the scene.
        val lineCount  = page.locator(".speech.mine").count()
        page.getByLabel("Your next line").click()
        page.getByLabel("Your next line").click()
        page.getByLabel("Your previous line").click()
        page.keyboard().press("ArrowRight")
        page.keyboard().press("ArrowRight")
        val position   = page.locator(".linenav .position").textContent()
        val focused    = page.locator(".speech.mine.focus").getAttribute("id") == page.locator(".speech.mine").nth(2).getAttribute("id")
        shot(page, "practice.png")
        // Saved for offline use (the plays come with it), then opened again with no network.
        page.waitForFunction("() => (document.querySelector('.offline-status')?.textContent || '').includes('Available offline')",
          null, new Page.WaitForFunctionOptions().setTimeout(30000))
        page.context().setOffline(true)
        page.reload()
        page.locator(".speech.mine").first().waitFor(new com.microsoft.playwright.Locator.WaitForOptions().setTimeout(15000))
        val offlineHidden = page.locator(".speech.mine .word.hidden").count()
        val offlineSaid   = page.locator(".offline-status").textContent().contains("Offline")
        shot(page, "offline.png")
        browser.close()
        assertTrue(
          signInOffered, url.contains("play=hamlet"), url.contains("as=HAMLET"), url.contains("view=first-letters"),
          hidden > 50, hint != null && hint.length <= 3, actOneGone, toBe, revealed, offlineHidden == hidden, offlineSaid, position == s"3 of $lineCount", focused,
        )
      }
    },
    test("someone signed in adds their own script and practices it with blank lines") {
      withBrowser { (browser, base) =>
        val page = context(browser, Some("ana@example.com")).newPage()
        page.navigate(base)
        page.locator("#new-script").fill("# Rehearsal\n\nTAMMY: I'm bored. Your house is so boring.\n\nCHARLIE: We could play Monopoly?\n\nTAMMY: Ew. No.")
        page.getByText("Save script").click()
        page.getByText("Saved Rehearsal, with 2 parts.").waitFor()
        page.locator(".card.mine a").getByText("Rehearsal").click()
        page.locator("#as").selectOption("TAMMY")
        page.getByText("My lines blank").click()
        page.locator(".speech.mine").first().waitFor()
        val mine      = page.locator(".speech.mine").count()
        val blanks    = page.locator(".speech.mine .word.hidden[data-hint='']").count()
        val cueShown  = page.getByText("We could play Monopoly?").isVisible
        // The other parts read aloud: it starts, marking where it is.
        page.getByText("Read the other parts aloud").click()
        page.locator(".speech.current").waitFor(new com.microsoft.playwright.Locator.WaitForOptions().setState(WaitForSelectorState.ATTACHED).setTimeout(5000))
        shot(page, "own-script.png")
        browser.close()
        assertTrue(mine == 2, blanks == 9, cueShown)
      }
    },
  ) @@ TestAspect.sequential @@ TestAspect.withLiveClock @@ TestAspect.timeout(3.minutes) @@
    (if TestDatabase.available then TestAspect.identity else TestAspect.ignore)
