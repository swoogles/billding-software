package com.billding.traffic.e2e

import com.billding.platform.hosting.AppContext
import com.billding.platform.testkit.{Chromium, LocalServer}
import com.billding.traffichost.TrafficApp
import com.microsoft.playwright.{Browser, Page}
import zio.test.*

/** The simulator in a real browser, served by its real server: it draws traffic that moves, and
  * once saved for offline use it opens again with no network. Leaves screenshots in
  * `apps/traffic/e2e/screenshots/`. Alone: `sbt trafficE2e/test`.
  */
object SmokeSpec extends ZIOSpecDefault:
  private val Cars = "#svg-container svg image"

  private def withPage[A](body: (Page, String) => A): A =
    val server = LocalServer.start(TrafficApp.routes(AppContext("http://127.0.0.1")))
    try Chromium.use(browser => body(browser.newContext(new Browser.NewContextOptions().setViewportSize(390, 844)).newPage(), server.baseUrl))
    finally server.stop()

  private def carPositions(page: Page): String =
    page.evaluate(s"() => Array.from(document.querySelectorAll('$Cars')).map(i => i.parentNode.getAttribute('transform')).join('|')").toString

  def spec = suite("Embouteillage")(
    test("the road is drawn, the cars move, and the controls are there") {
      withPage { (page, baseUrl) =>
        page.navigate(baseUrl)
        page.waitForSelector(Cars, new Page.WaitForSelectorOptions().setTimeout(15000))
        val before = carPositions(page)
        page.waitForTimeout(1500)
        val after = carPositions(page)
        val controls = page.locator(".controls button").count()
        Chromium.shot(page, "smoke.png")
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
        Chromium.shot(page, "offline.png")
        assertTrue(page.locator(Cars).count() > 1, status.contains("Offline"))
      }
    },
  ) @@ TestAspect.sequential
