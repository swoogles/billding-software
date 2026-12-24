package co.wtf.openspaces

import com.microsoft.playwright.options.WaitForSelectorState
import zio.*
import neotype.unwrap
import com.jamesward.ziohttp.mcp.{McpEventName, McpEventSignal}
import com.jamesward.ziohttp.mcp.client.{McpClientConfig, McpEventsClient}
import zio.test.*
import zio.test.Assertion.*
import zio.http.*
import com.microsoft.playwright.{Browser, Page, BrowserContext}
import com.billding.platform.testkit.{Chromium, LocalServer}
import co.wtf.openspaces.auth.AuthenticatedTicketService
import co.wtf.openspaces.discussions.{DiscussionState, DiscussionStore}

/** E2E tests using Playwright Java SDK with embedded server.
  *
  * Runs a full embedded server with WebSocket support, static files, and test auth.
  * Uses in-memory/no-op service implementations (no database required).
  * Alone: `sbt openspacesE2e/test`.
  *
  * Set HEADLESS=false for visible browser debugging
  * Set SKIP_E2E=true to skip these tests
  */
object PlaywrightE2ESpec extends ZIOSpecDefault:

  // Set SKIP_E2E=true to skip E2E tests (e.g., in CI without browsers)
  // First run: sbt "openspacesE2e/Test/runMain com.microsoft.playwright.CLI install chromium"
  val skipE2E: Boolean = sys.env.getOrElse("SKIP_E2E", "false").toBoolean



  // ============================================
  // Embedded Test Server (full WebSocket support)
  // ============================================

  /** Full test server with WebSocket, ticket routes, static files, and test auth.
    * Uses in-memory services (no database required).
    */
  type McpEnv = co.wtf.openspaces.mcp.OpenSpacesMcp.Env

  val embeddedServerLayer: ZLayer[SessionService & BackendSocketApp & TicketRoutesApp & co.wtf.openspaces.auth.AuthRoutes & McpEnv & co.wtf.openspaces.mcp.ScheduleEvents & Client, Throwable, Unit] =
    ZLayer.scoped {
      for
        // Get WebSocket and ticket routes from services
        socketApp <- ZIO.service[BackendSocketApp]
        ticketRoutesApp <- ZIO.service[TicketRoutesApp]
        // Auth status and the admin API, as in production (the preview server mounts them the same way).
        authRoutes <- ZIO.serviceWith[co.wtf.openspaces.auth.AuthRoutes](a => co.wtf.openspaces.auth.AdminGuard(a.routes))
        mcpEnv <- ZIO.environment[McpEnv]
        scheduleEvents <- ZIO.service[co.wtf.openspaces.mcp.ScheduleEvents]

        // Test sign-in: sets TestGate's cookie, which then signs every request in as this user,
        // as central sign-in's session cookie does in production.
        testAuthRoute = Routes(
          Method.GET / "api" / "test" / "auth" -> Handler.fromFunctionZIO { (req: zio.http.Request) =>
            val username = req.url.queryParams.queryParam("username").getOrElse("testuser")
            ZIO.succeed(
              Response.ok
                .addHeader(Header.SetCookie(
                  Cookie.Response(TestGate.UserCookie, username, isHttpOnly = true)
                    .copy(path = Some(Path.root), maxAge = Some(java.time.Duration.ofHours(8)))
                ))
                .addHeader(Header.SetCookie(
                  Cookie.Response("github_username", username)
                    .copy(path = Some(Path.root), maxAge = Some(java.time.Duration.ofHours(8)))
                ))
            )
          },
        )

        // The port first, then the routes, which need the address (the MCP view's script URL).
        base <- LocalServer.serveAt { base =>
          val mcpRoutes = co.wtf.openspaces.mcp.OpenSpacesMcp.routes(base, Some(scheduleEvents.pollAndPush)).provideEnvironment(mcpEnv)
          ZIO.succeed(TestGate(StaticFileRoutes.routes ++ testAuthRoute ++ socketApp.socketRoutes ++ ticketRoutesApp.routes ++ authRoutes ++ mcpRoutes))
        }
        _ <- ZIO.succeed(baseRef.set(base))
        // The beat, as in production: pages replace a connection that stops hearing it.
        _ <- ZIO.serviceWithZIO[SessionService](_.startWebSocketKeepAlive())
      yield ()
    }

  // ============================================
  // Test Helpers
  // ============================================

  def withPage[A](test: Page => Task[A]): ZIO[Browser, Throwable, A] =
    ZIO.serviceWithZIO[Browser] { browser =>
      ZIO.scoped {
        for
          context <- ZIO.acquireRelease(
            ZIO.attemptBlocking {
              browser.newContext(
                new Browser.NewContextOptions()
                  .setViewportSize(390, 844)
              )
            }
          )(ctx => ZIO.attemptBlocking(ctx.close()).orDie)
          page <- ZIO.attemptBlocking {
                    val p = context.newPage()
                    p.setDefaultTimeout(30000) // fail a stuck browser call instead of hanging the suite
                    p
                  }
          result <- test(page)
        yield result
      }
    }

  // The embedded server's address (LocalServer picks a free port on 127.0.0.1), set by its layer.
  private val baseRef = java.util.concurrent.atomic.AtomicReference[String]()
  def baseUrl: String = baseRef.get

  def authenticate(page: Page, username: String): Task[Unit] =
    ZIO.attemptBlocking {
      page.navigate(s"$baseUrl/api/test/auth?username=$username")
    }.unit

  def goToApp(page: Page): Task[Unit] =
    ZIO.attemptBlocking {
      page.navigate(baseUrl)
      // Wait for static content to load
      page.waitForLoadState()
    }.unit

  // ============================================
  // Retry Helpers
  // ============================================

  /** Retry a condition check with short intervals until it passes or times out.
    * Much faster than fixed Thread.sleep since it returns as soon as condition is met.
    */
  def waitUntil(
    page: Page,
    condition: String => Boolean,
    description: String,
    maxDuration: Duration = 10.seconds,
    interval: Duration = 100.millis,
  ): Task[String] =
    ZIO
      .attemptBlocking {
        val content = page.content()
        if condition(content) then content
        else
          val shown = page.evaluate("document.body ? document.body.innerText : ''").toString.replaceAll("\\s+", " ").take(400)
          throw new Exception(s"Condition not met: $description. ${page.url} shows: $shown")
      }
      .retry(Schedule.spaced(interval) && Schedule.upTo(maxDuration))
      .mapError(e => new Exception(s"Timed out. ${e.getMessage}", e))

  /** Wait for an element to appear and return it. */
  def waitForElement(
    page: Page,
    selector: String,
    timeout: Duration = 10.seconds,
  ): Task[com.microsoft.playwright.ElementHandle] =
    ZIO.attemptBlocking {
      page.waitForSelector(
        selector,
        new com.microsoft.playwright.Page.WaitForSelectorOptions()
          .setTimeout(timeout.toMillis.toDouble),
      )
    }

  /** Click an element, with retry if needed. */
  def clickElement(
    page: Page,
    selector: String,
    timeout: Duration = 5.seconds,
  ): Task[Unit] =
    ZIO
      .attemptBlocking {
        val element = page.locator(selector)
        element.click()
      }
      .retry(Schedule.spaced(100.millis) && Schedule.upTo(timeout))

  // ============================================
  // Tests
  // ============================================

  override def spec = suite("Playwright E2E")(
    test("the MCP Apps schedule view renders the app's schedule inside a sandboxed host frame") {
      withPage { page =>
        for
          // Same origin as /mcp, as a host's own page would be for its MCP client.
          _ <- ZIO.attemptBlocking(page.navigate(s"$baseUrl/manifest.webmanifest"))
          _ <- ZIO.attemptBlocking(page.setContent(McpAppsHost.page))
          frame <- ZIO.attemptBlocking {
            val view = page.frameLocator("#view")
            view.locator(".LinearScheduleView .LinearRoomSlot").first().waitFor()
            view
          }
          rendered <- ZIO.attemptBlocking(frame.locator(".AgentView").innerText())
          boxed <- ZIO.attemptBlocking(frame.locator(".TopicCard").first().evaluate("e => getComputedStyle(e).borderTopStyle").toString)
          calls <- ZIO.attemptBlocking(page.evaluate("window.hostLog.filter(m => m === 'tools/call').length").toString)
          log <- ZIO.attemptBlocking(page.evaluate("window.hostLog.join(',')").toString)
          _ <- ZIO.attemptBlocking(page.screenshot(new Page.ScreenshotOptions().setPath(java.nio.file.Paths.get("target/agentview-e2e.png")).setFullPage(true)))
        yield assertTrue(
          rendered.contains("OpenSpaces schedule"),
          boxed == "solid", // styled: the shared stylesheet reached it
          rendered.contains(DiscussionState.exampleWithDiscussions.data.values.filter(_.roomSlot.isDefined).head.topic.unwrap),
          log.startsWith("ui/initialize,ui/notifications/initialized,"), // nothing before the handshake
          calls == "2", // schedule_state, then live_ticket
        )
      }
    },
    test("an MCP subscriber gets activity.created when someone creates an activity in the web app") {
      val description = "E2E events: sunrise snowshoe"
      ZIO.scoped {
        for
          client   <- McpEventsClient.connect(
                        McpClientConfig(s"$baseUrl/mcp", headers = Headers(Header.Authorization.Bearer("test_token_mcp-subscriber"))),
                      )
          received <- client
                        .subscribe(McpEventName("activity.created"), zio.json.ast.Json.Obj())
                        .collect { case McpEventSignal.Event(e) => e.data }
                        .filter(_.asObject.flatMap(_.get("description")).contains(zio.json.ast.Json.Str(description)))
                        .take(1)
                        .runCollect
                        .fork
          _        <- ZIO.sleep(500.millis) // let the subscription start
          _        <- withPage { page =>
                        for
                          _ <- authenticate(page, "e2e-events-user")
                          _ <- goToApp(page)
                          _ <- waitForElement(page, ".bottom-tabs", 15.seconds)
                          _ <- waitUntil(page, _.contains("bottom-tab-create"), "plus button", maxDuration = 5.seconds)
                          _ <- clickElement(page, ".bottom-tab-create")
                          _ <- waitForElement(page, ".CreateSheet--open", 5.seconds)
                          _ <- clickElement(page, ".CreateSheet-typeBtn:has-text('Activity')")
                          _ <- waitForElement(page, ".CreateSheet-form", 5.seconds)
                          _ <- ZIO.attemptBlocking {
                                 page.locator(".CreateSheet-input[type='text']").fill(description)
                                 val when = java.time.LocalDateTime.now().plusDays(1).withHour(7).withMinute(0)
                                 page.locator(".CreateSheet-input[type='datetime-local']")
                                   .fill(when.format(java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")))
                               }
                          _ <- clickElement(page, ".CreateSheet-submitBtn:has-text('Create Activity')")
                        yield ()
                      }
          events   <- received.join.timeoutFail(new Exception("no activity.created event"))(15.seconds)
          creator   = events.head.asObject.flatMap(_.get("creator"))
        yield assertTrue(events.size == 1, creator.contains(zio.json.ast.Json.Str("e2e-events-user")))
      }
    },
    test("the MCP Apps view updates live: an activity created in the web app appears in it") {
      val description = "E2E live: moonlight ski tour"
      ZIO.serviceWithZIO[Browser] { browser =>
      withPage { viewPage =>
        for
          _ <- ZIO.attemptBlocking(viewPage.navigate(s"$baseUrl/manifest.webmanifest"))
          _ <- ZIO.attemptBlocking(viewPage.setContent(McpAppsHost.page))
          view = viewPage.frameLocator("#view")
          _ <- ZIO.attemptBlocking(view.locator(".AgentView-live").waitFor()) // the socket is connected
          _ <- withPage { appPage =>
                 for
                   _ <- authenticate(appPage, "e2e-live-user")
                   _ <- goToApp(appPage)
                   _ <- waitForElement(appPage, ".bottom-tabs", 15.seconds)
                   _ <- waitUntil(appPage, _.contains("bottom-tab-create"), "plus button", maxDuration = 5.seconds)
                   _ <- clickElement(appPage, ".bottom-tab-create")
                   _ <- waitForElement(appPage, ".CreateSheet--open", 5.seconds)
                   _ <- clickElement(appPage, ".CreateSheet-typeBtn:has-text('Activity')")
                   _ <- waitForElement(appPage, ".CreateSheet-form", 5.seconds)
                   _ <- ZIO.attemptBlocking {
                          appPage.locator(".CreateSheet-input[type='text']").fill(description)
                          val when = java.time.LocalDateTime.now().plusDays(1).withHour(21).withMinute(0)
                          appPage.locator(".CreateSheet-input[type='datetime-local']")
                            .fill(when.format(java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")))
                        }
                   _ <- clickElement(appPage, ".CreateSheet-submitBtn:has-text('Create Activity')")
                 yield ()
               }.provideEnvironment(ZEnvironment(browser))
          shown <- ZIO.attemptBlocking {
                     view.locator(s"text=$description").first().waitFor()
                     view.locator(".AgentView").innerText()
                   }
          calls <- ZIO.attemptBlocking(viewPage.evaluate("window.hostLog.filter(m => m === 'tools/call').length").toString)
        yield assertTrue(shown.contains(description), calls == "2") // schedule_state, then live_ticket: no polling
      }
      }
    },
    test("server starts and serves index.html") {
      withPage { page =>
        for
          _ <- goToApp(page)
          result <- ZIO.attemptBlocking {
            val title = page.title()
            val content = page.content()
            title.nonEmpty || content.contains("html")
          }
        yield assertTrue(result)
      }
    },

    test("test auth sets cookies") {
      withPage { page =>
        for
          _ <- authenticate(page, "e2e-test-user")
          result <- ZIO.attemptBlocking {
            import scala.jdk.CollectionConverters.*
            val cookies = page.context().cookies().asScala.toList
            val hasGithubUsername = cookies.exists(_.name == "github_username")
            val signedIn = cookies.exists(_.name == TestGate.UserCookie)
            val noTokens = !cookies.exists(_.name == "access_token")
            hasGithubUsername && signedIn && noTokens
          }
        yield assertTrue(result)
      }
    },

    test("static files are served") {
      withPage { page =>
        for
          // Check the response itself: reading a multi-megabyte bundle back through page.content() can stall Playwright.
          response <- ZIO.attemptBlocking {
            val r = page.navigate(s"$baseUrl/client.js")
            (r.status(), Option(r.headers().get("content-type")).getOrElse(""))
          }
        yield assertTrue(response._1 == 200, response._2.contains("javascript"))
      }
    },

    test("ticket endpoint is accessible from browser JS") {
      withPage { page =>
        for
          _ <- authenticate(page, "ticket-test-user")
          _ <- goToApp(page)
          result <- ZIO.attemptBlocking {
            // Wait for page to load
            page.waitForSelector(".bottom-tabs",
              new com.microsoft.playwright.Page.WaitForSelectorOptions().setTimeout(10000))

            // Fetch /ticket from the browser the way the client does: the session cookie travels
            // with it, and whatever token the page sends is ignored. Without the session (cookies
            // omitted) a made-up token gets nothing.
            val jsResult = page.evaluate("""
              (async () => {
                const ticketWith = async (token, credentials) => {
                  const response = await fetch('/ticket', { headers: { 'Authorization': token }, credentials });
                  return { ok: response.ok, body: await response.text() };
                };
                const own = await ticketWith('Bearer ignored', 'same-origin');
                const bogus = await ticketWith('Bearer not-a-real-token', 'omit');
                return { ownOk: own.ok, ownHasUuid: own.body.includes('uuid'), bogusOk: bogus.ok };
              })()
            """).asInstanceOf[java.util.Map[String, Any]]
            (
              jsResult.get("ownOk") == true && jsResult.get("ownHasUuid") == true,
              jsResult.get("bogusOk") == false,
            )
          }
          (ownTokenGetsTicket, bogusTokenRefused) = result
        yield assertTrue(ownTokenGetsTicket, bogusTokenRefused)
      }
    },

    test("authenticated user receives WebSocket state and UI renders server data") {
      withPage { page =>
        for
          // Authenticate as test user
          _ <- authenticate(page, "e2e-ws-test-user")

          // Navigate to app - this triggers WebSocket connection and state sync
          // The client connects to /discussions WebSocket, fetches ticket, sends it,
          // and receives StateReplace messages which populate the UI
          _ <- goToApp(page)

          // Wait for the bottom navigation bar to appear - this indicates:
          // 1. User is authenticated (cookies were set)
          // 2. JavaScript has loaded and executed
          // 3. WebSocket connection established and initial state received
          // The bottom-tabs only renders when hasAuthCookies is true
          _ <- waitForElement(page, ".bottom-tabs", 15.seconds)

          // Wait for server data to appear in the UI (retries until condition met)
          // These are discussion topics from DiscussionState.exampleWithDiscussions
          content <- waitUntil(
            page,
            condition = { content =>
              val hasContinuousDeploymentTopic = content.contains("Continuous Deployment")
              val hasEmotionalEnergyTopic = content.contains("emotional energy") || content.contains("Managing emotional")
              val hasCoffeeTopic = content.contains("great cup") || content.contains("coffee")
              // Everything asserted below, together: a title can show before its card has rendered.
              (hasContinuousDeploymentTopic || hasEmotionalEnergyTopic || hasCoffeeTopic) &&
                content.contains("bottom-tabs") && content.contains("TopicCard")
            },
            description = "server-seeded topics, rendered as topic cards",
            maxDuration = 30.seconds, // the first sync can be slow while the whole suite runs in one JVM
          )
        yield assertTrue(content.contains("bottom-tabs"), content.contains("TopicCard"))
      }
    },

    test("a connection dropped while offline shows, and the app reconnects on its own when the network returns") {
      withPage { page =>
        for
          // Keep hold of the page's sockets: going offline doesn't close an open one, so the test does.
          _ <- ZIO.attemptBlocking(page.addInitScript(
                 "(() => { const Real = WebSocket; window.__sockets = [];" +
                 " window.WebSocket = function (...a) { const ws = new Real(...a); window.__sockets.push(ws); return ws; };" +
                 " window.WebSocket.prototype = Real.prototype; Object.assign(window.WebSocket, Real); })()"))
          _ <- authenticate(page, "e2e-reconnect-user")
          _ <- goToApp(page)
          _ <- waitForElement(page, "[data-connection=connected]", 20.seconds)
          // The page notes the moment the indicator leaves "connected". The app can get back in the
          // instant before the test goes offline, so a test that only looked now and then could miss it.
          _ <- ZIO.attemptBlocking(page.evaluate(
                 """() => {
                   window.__sawDrop = false
                   const check = () => {
                     const app = document.querySelector('[data-connection]')
                     if (app && app.dataset.connection !== 'connected') window.__sawDrop = true
                   }
                   new MutationObserver(check).observe(document.body,
                     { subtree: true, childList: true, attributes: true, attributeFilter: ['data-connection'] })
                 }"""))
          // Closed first: with the network already off, the close handshake would never finish.
          _ <- ZIO.attemptBlocking(page.evaluate("window.__sockets.forEach(ws => ws.close())"))
          _ <- ZIO.attemptBlocking(page.context().setOffline(true))
          _ <- ZIO.attemptBlocking(page.waitForFunction("() => window.__sawDrop"))
          _ <- ZIO.attemptBlocking(page.context().setOffline(false))
          // No reload: a new socket, open, and the indicator says so.
          _ <- ZIO.attemptBlocking(page.waitForFunction(
                 "() => window.__sockets.length > 1 && window.__sockets.at(-1).readyState === 1 && " +
                   "document.querySelector('[data-connection=connected]') !== null"))
        yield assertCompletes
      }
    },

    test("a connection that dies silently is replaced, and what happened meanwhile shows") {
      import com.billding.platform.testkit.Chromium
      ZIO.serviceWithZIO[Browser](browser => withPage { page =>
        withPage { other =>
          def title(p: Page) = p.getByText("Severed hike")
          for
            _ <- ZIO.attemptBlocking(Chromium.severable(page))
            _ <- authenticate(page, "e2e-severed-user")
            _ <- goToApp(page)
            _ <- waitForElement(page, "[data-connection=connected]", 20.seconds)
            // Long enough for the server's first beat, so the page knows to expect them.
            _ <- ZIO.attemptBlocking(page.waitForTimeout(11000))
            _ <- ZIO.attemptBlocking(Chromium.sever(page))
            _ <- authenticate(other, "e2e-other-user")
            _ <- goToApp(other)
            _ <- waitForElement(other, "[data-connection=connected]", 20.seconds)
            before <- ZIO.attemptBlocking {
                        other.locator(".bottom-tab-create").click()
                        other.locator(".CreateSheet-typeBtn:has-text('Activity')").click()
                        other.locator(".CreateSheet-input[type='text']").fill("Severed hike")
                        val at = java.time.LocalDateTime.now().plusDays(1).withHour(15).withMinute(0)
                        other.locator(".CreateSheet-input[type='datetime-local']").fill(at.format(java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")))
                        other.locator(".CreateSheet-submitBtn:has-text('Create Activity')").click()
                        List(other, page).foreach(_.locator(".bottom-tab:has-text('Schedule')").click())
                        title(other).first().waitFor()
                        title(page).count()
                      }
            // No reload, and still connected once the dead socket finally closes.
            _     <- ZIO.attemptBlocking(title(page).first().waitFor(new com.microsoft.playwright.Locator.WaitForOptions().setTimeout(40000)))
            _     <- ZIO.attemptBlocking(page.waitForTimeout(5000))
            still <- ZIO.attemptBlocking(page.locator("[data-connection=connected]").count())
            // The dead one and its one replacement: its late close starts no other.
            made  <- ZIO.attemptBlocking(Chromium.sockets(page))
          yield assertTrue(before == 0, still == 1, made == 2)
        }.provideEnvironment(ZEnvironment(browser))
      })
    },
    test("user can vote on topic and see vote count increment") {
      withPage { page =>
        for
          // Authenticate as a user who is NOT a facilitator of any sample topic
          // Sample topics are facilitated by: Bill, Emma, John
          _ <- authenticate(page, "e2e-voter-user")
          _ <- ZIO.attemptBlocking(com.billding.platform.testkit.Chromium.countBursts(page))
          _ <- goToApp(page)

          // Wait for Topics view to load with topic cards
          _ <- waitForElement(page, ".bottom-tabs", 15.seconds)
          _ <- clickElement(page, ".bottom-tab:has-text('Topics')")
          _ <- waitForElement(page, ".TopicCard", 10.seconds)

          // Verify no topic has "interested" state yet (user hasn't voted)
          beforeContent <- ZIO.attemptBlocking(page.content())
          _ <- ZIO.when(beforeContent.contains("data-vote=\"yes\"")) {
            ZIO.fail(new Exception("Topic already shows interested state before voting"))
          }

          // Find the first topic card and perform a swipe right gesture to vote "Interested"
          // SwipeCard requires dragging past 35% of card width
          _ <- ZIO.attemptBlocking {
            val topicCard = page.locator(".TopicCard").first()
            // The list may redraw while the card animates in, replacing it. So scroll to whichever is
            // first in one go (Playwright's own scroll fails if the card is replaced midway), and
            // drag once it has stayed put.
            def place() =
              page.evaluate("() => document.querySelector('.TopicCard')?.scrollIntoView({ block: 'center', behavior: 'instant' })")
              page.waitForTimeout(250)
              Option(topicCard.boundingBox()).map(b => (b.x, b.y, b.width, b.height))
            val (x, y, width, height) = Iterator.continually(place()).take(40).sliding(2)
              .collectFirst { case Seq(Some(a), Some(b)) if a == b => b }
              .getOrElse(throw new Exception("The first topic card never settled"))
            val startX = x + width * 0.3
            val startY = y + height / 2
            val endX = x + width * 0.85 // Drag right past threshold

            // Simulate mouse drag for swipe
            page.mouse().move(startX, startY)
            page.mouse().down()
            page.mouse().move(endX, startY, new com.microsoft.playwright.Mouse.MoveOptions().setSteps(10))
            page.mouse().up()
          }

          // Wait for vote to be registered - card should now show "interested" state
          // This indicates the vote was sent to server and state was updated
          _ <- waitUntil(
            page,
            condition = { content =>
              content.contains("data-vote=\"yes\"")
            },
            description = "vote to be registered (card shows interested state)",
            maxDuration = 10.seconds,
          )

          pops <- ZIO.attemptBlocking { page.waitForTimeout(400); com.billding.platform.testkit.Chromium.pops(page) }

          // The count opens the list of who's interested; its own tap closes it, and so does one anywhere else.
          closed <- ZIO.attemptBlocking {
            val open  = page.locator(".People")
            val count = page.locator(".TopicCard [aria-expanded]").first()
            def wait(shown: Boolean) = open.waitFor(new com.microsoft.playwright.Locator.WaitForOptions()
              .setState(if shown then WaitForSelectorState.ATTACHED else WaitForSelectorState.DETACHED).setTimeout(5000))
            for closing <- List(() => count.click(), () => page.locator(".TopicSection-title").last().click(), () => count.click()) do
              count.click(); wait(true)
              closing(); wait(false)
            open.count()
          }
        yield assertTrue(closed == 0, pops == 1)
      }
    },

    test("user can create activity via plus button and see it in schedule") {
      val activityDescription = "E2E Test Hike to Mountain Peak"

      withPage { page =>
        for
          // Authenticate as test user
          _ <- authenticate(page, "e2e-activity-test-user")
          _ <- goToApp(page)

          // Wait for bottom nav (indicates app is ready and WebSocket connected)
          _ <- waitForElement(page, ".bottom-tabs", 15.seconds)

          // Wait for WebSocket to be ready (connection status indicator or just a brief moment)
          _ <- waitUntil(
            page,
            _.contains("bottom-tab-create"),
            "plus button to be clickable",
            maxDuration = 5.seconds,
          )

          // Click the plus button to open CreateSheet
          _ <- clickElement(page, ".bottom-tab-create")

          // Wait for CreateSheet to open
          _ <- waitForElement(page, ".CreateSheet--open", 5.seconds)

          // Click Activity type button
          _ <- clickElement(page, ".CreateSheet-typeBtn:has-text('Activity')")

          // Wait for form to appear
          _ <- waitForElement(page, ".CreateSheet-form", 5.seconds)

          // Fill in the activity form
          _ <- ZIO.attemptBlocking {
            // Fill description
            val descInput = page.locator(".CreateSheet-input[type='text']")
            descInput.fill(activityDescription)

            // Set time to tomorrow at 2pm
            val timeInput = page.locator(".CreateSheet-input[type='datetime-local']")
            val tomorrow = java.time.LocalDateTime.now().plusDays(1).withHour(14).withMinute(0)
            val formatted = tomorrow.format(java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm"))
            timeInput.fill(formatted)
          }

          // Click Create Activity button
          _ <- clickElement(page, ".CreateSheet-submitBtn:has-text('Create Activity')")

          // Wait for CreateSheet to close (indicates successful creation)
          _ <- waitUntil(
            page,
            content => !content.contains("CreateSheet--open"),
            "CreateSheet to close after activity creation",
            maxDuration = 5.seconds,
          )

          // Navigate to Schedule view
          _ <- clickElement(page, ".bottom-tab:has-text('Schedule')")

          // Wait for activity to appear in the schedule (retries until found)
          content <- waitUntil(
            page,
            condition = { content =>
              val hasActivity = content.contains(activityDescription) || content.contains("E2E Test Hike")
              val hasScheduleView = content.contains("LinearScheduleView") ||
                                    content.contains("LinearDay") ||
                                    content.contains("Schedule")
              hasActivity && hasScheduleView
            },
            description = s"activity '$activityDescription' to appear in schedule",
            maxDuration = 10.seconds,
          )
        yield assertTrue(content.nonEmpty)
      }
    },
  ).provide(
    embeddedServerLayer,
    Chromium.layer,
    BackendSocketApp.layer,
    TicketRoutesApp.layer,
    co.wtf.openspaces.auth.AuthRoutes.layer,
    TestLayers.profilesLayer,
    SessionService.layer,
    TestLayers.boardLayer,
    AuthenticatedTicketService.layer,
    // Discussion store (in-memory with sample data for E2E verification)
    InMemoryDiscussionDb.storeLayer(DiscussionState.exampleWithDiscussions),
    // Test layers (in-memory/no-op implementations)
    TestLayers.lightningTalkServiceLayer,
    TestLayers.hackathonProjectServiceLayer,
    TestLayers.activityServiceLayer,
    TestLayers.slackNotifierLayer,
    TestLayers.confirmedActionRepositoryLayer,
    TestLayers.userRepositoryLayer,
    TestLayers.locationServiceLayer,
    TestLayers.discussionRepositoryLayer,
    TestLayers.schedulingServiceLayer,
    RandomActionSpawner.layer(initialActive = false),
    ChaosControl.fromSpawner,
    ZLayer.succeed[co.wtf.openspaces.weather.WeatherService]((_, _) => ZIO.succeed(Nil)),
    co.wtf.openspaces.mcp.ScheduleEvents.layer,
    Client.default,
  ) @@ TestAspect.sequential @@ TestAspect.withLiveClock @@ TestAspect.timeout(2.minutes) @@
    (if skipE2E then TestAspect.ignore else TestAspect.identity)
