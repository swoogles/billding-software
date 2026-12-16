package crestedbutte.e2e

import com.microsoft.playwright.options.Geolocation
import zio.test.*
import E2ESupport.*

object LocationSpec extends ZIOSpecDefault:
  def spec = suite("Bus location")(
    test("only a tap asks for GPS, selects the closest stop and sends no coordinates") {
      withApp { (page, url) =>
        page.context().grantPermissions(java.util.List.of("geolocation"))
        page.context().setGeolocation(new Geolocation(38.555314, -106.935922))
        var posts = 0
        page.onRequest(r => if r.method() == "POST" || r.url().contains("38.555") then posts += 1)
        loadSelector(page, url)
        val manual = page.locator(".selected-origin").count() == 0
        page.getByText("Use my location").click()
        val located = pollUntil(page)(page.locator(".selected-origin").allTextContents().toString.contains("Gunnison Library"))
        page.getByText("Change").click()
        val reset = page.locator(".selected-origin").count() == 0
        assertTrue(manual, located, reset, posts == 0)
      }
    },
  )
