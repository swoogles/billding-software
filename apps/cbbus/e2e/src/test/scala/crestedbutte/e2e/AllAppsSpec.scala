package crestedbutte.e2e

import com.billding.cbbus.CbBusApp
import com.billding.platform.hosting.*
import com.billding.platform.testkit.Chromium
import zio.*
import zio.http.*
import zio.test.*

object AllAppsSpec extends ZIOSpecDefault:
  // The client skips service worker registration on *.localhost during development.
  private val bus = new HostedApp:
    export CbBusApp.{access, name, subdomain, routes}
    override val extraHosts = Set("127.0.0.1")

  private val home = new HostedApp:
    val name      = "launcher"
    val subdomain = ""
    val access    = Access.Public
    def routes(context: AppContext) =
      ZIO.succeed(Routes(Method.GET / "" -> handler(Response.text("App list"))))

  def spec = test("All apps leaves CB Buses for the launcher with the offline copy installed") {
    (for
      // Bind first so the host can put the actual port in the redirect.
      port   <- Server.install(Routes.empty)
      config  = HostConfig(port, "localhost")
      routes <- Host.build(config, List(home, bus), Gatekeeper.none)
      _      <- Server.install(routes)
      result <- ZIO.attemptBlocking {
                  Chromium.use { browser =>
                    val page = Chromium.phone(browser).newPage()
                    E2ESupport.navigate(page, s"http://127.0.0.1:$port")
                    page.getByText("Available offline").waitFor()
                    page.locator("a[aria-label='All apps']").click()
                    page.waitForURL(config.publicUrl("") + "/")
                    assertTrue(page.locator("body").innerText() == "App list")
                  }
                }
    yield result).provideSome[Scope](Server.defaultWith(_.binding("127.0.0.1", 0)))
  }
