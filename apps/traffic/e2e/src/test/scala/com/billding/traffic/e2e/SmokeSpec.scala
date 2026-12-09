package com.billding.traffic.e2e

import com.microsoft.playwright.{Browser, Page, Playwright}
import zio.test.*

import java.nio.file.{Files, Paths}

/** The simulator in a real browser, served by its real server: it draws traffic that moves, and
  * once saved for offline use it opens again with no network. Leaves screenshots in
  * `apps/traffic/e2e/screenshots/`. Alone: `sbt trafficE2e/test`.
  */
object SmokeSpec extends ZIOSpecDefault:
  private val screenshots = Paths.get("screenshots")

  private val Cars = "#svg-container svg image"

  private def withPage[A](body: (Page, String) => A): A =
    val server = StaticServer.start()
    val pw     = Playwright.create()
    try
      val browser = pw.chromium().launch()
      val context = browser.newContext(new Browser.NewContextOptions().setViewportSize(390, 844))
      try settled(body(context.newPage(), server.baseUrl))
      finally browser.close()
    finally
      pw.close()
      server.stop()

  /** assertTrue checks lazily; read it while the browser is still open. */
  private def settled[A](result: A): A =
    result match
      case r: TestResult => r.isSuccess
      case _             => ()
    result

  private def carPositions(page: Page): String =
    page.evaluate(s"() => Array.from(document.querySelectorAll('$Cars')).map(i => i.parentNode.getAttribute('transform')).join('|')").toString

  private def shot(page: Page, name: String): Unit =
    Files.createDirectories(screenshots)
    page.screenshot(new Page.ScreenshotOptions().setPath(screenshots.resolve(name)).setFullPage(true))

  def spec = suite("Embouteillage")(
    test("the road is drawn, the cars move, and the controls are there") {
      withPage { (page, baseUrl) =>
        page.navigate(baseUrl)
        page.waitForSelector(Cars, new Page.WaitForSelectorOptions().setTimeout(15000))
        val before = carPositions(page)
        page.waitForTimeout(1500)
        val after = carPositions(page)
        val controls = page.locator(".controls button").count()
        shot(page, "smoke.png")
        assertTrue(page.locator(Cars).count() > 1, before != after, controls > 0)
      }
    },
    test("once saved for offline use, it opens and runs with no network") {
      withPage { (page, baseUrl) =>
        page.navigate(baseUrl)
        page.waitForFunction(
          "() => (document.querySelector('.offline-status')?.textContent || '').includes('Available offline')",
          null,
          new Page.WaitForFunctionOptions().setTimeout(20000),
        )
        page.context().setOffline(true)
        page.reload()
        page.waitForSelector(Cars, new Page.WaitForSelectorOptions().setTimeout(15000))
        val status = page.locator(".offline-status").textContent()
        shot(page, "offline.png")
        assertTrue(page.locator(Cars).count() > 1, status.contains("Offline"))
      }
    },
  ) @@ TestAspect.sequential
