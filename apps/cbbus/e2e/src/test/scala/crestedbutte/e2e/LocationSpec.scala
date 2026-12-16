package crestedbutte.e2e

import com.microsoft.playwright.options.Geolocation
import zio.test.*
import E2ESupport.*

object LocationSpec extends ZIOSpecDefault:
  def spec = suite("Bus location")(
    test("an opted-in browser checks device permission before sharing and preselects only the first origin") {
      withApp { (page, url) =>
        val bus = url.replace("127.0.0.1", "bus.localhost")
        page.context().grantPermissions(java.util.List.of("geolocation"))
        page.context().setGeolocation(new Geolocation(38.555314, -106.935922))
        var calls = List.empty[String]
        var payload = ""
        page.route("**/api/location/*", route => {
          val req = route.request()
          calls = calls :+ req.method()
          if req.method() == "POST" then payload = req.postData()
          route.fulfill(new com.microsoft.playwright.Route.FulfillOptions()
            .setHeaders(java.util.Map.of("Access-Control-Allow-Origin", bus, "Access-Control-Allow-Credentials", "true"))
            .setContentType("application/json").setBody("""{"version":"browser-one"}"""))
        })
        loadSelector(page, bus)
        val selected = pollUntil(page)(page.locator(".selected-origin").allTextContents().toString.contains("Gunnison Library"))
        val sent = payload.contains("browser-one") && payload.contains("38.555")
        val sequence = calls
        assertTrue(selected, sent, sequence == List("GET", "POST"))
      }
    },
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
