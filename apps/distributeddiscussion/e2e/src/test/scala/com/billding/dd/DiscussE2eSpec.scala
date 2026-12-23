package com.billding.dd

import com.billding.platform.hosting.{FileStore, SignedInUser}
import com.billding.platform.testkit.{Chromium, LocalServer, TestDatabase}
import com.microsoft.playwright.{Locator, Page, Route}
import com.microsoft.playwright.options.WaitForSelectorState
import zio.*
import zio.test.*

import java.nio.file.Files
import scala.jdk.CollectionConverters.*

/** Discuss on a phone, through the real server: your name changed where it's shown, a problem that
  * can be dismissed, and a turn recorded (silence, from a pretend microphone) and sent.
  */
object DiscussE2eSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  def spec = suite("Discuss on a phone")(
    test("change your name, dismiss a problem, start a discussion, record and send") {
      ZIO.scoped {
        for
          ds   <- TestDatabase.pool(DistributedDiscussionApp.Schema)
          dir  <- ZIO.attemptBlocking(Files.createTempDirectory("discuss-e2e"))
          app  <- DistributedDiscussionApp.build(ds, DdConfig(dir, "ffmpeg", "ffprobe"), FileStore.folder(dir))
          base <- LocalServer.serve(app)
          seen <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val context = Chromium.phone(browser, Some("ana@example.com"))
              context.setExtraHTTPHeaders(Map(SignedInUser.HeaderName -> "ana@example.com", SignedInUser.GrantedHeader -> "true").asJava)
              val page = context.newPage()
              page.setDefaultTimeout(8000)
              page.addInitScript("navigator.mediaDevices.getUserMedia = async () => new AudioContext().createMediaStreamDestination().stream")
              Chromium.countBursts(page)
              page.navigate(base)
              val gone = new Locator.WaitForOptions().setState(WaitForSelectorState.DETACHED)

              def rename(to: String): Unit =
                page.locator("button[aria-label^='Your name']").click()
                Chromium.shot(page, "name-editing.png")
                page.locator("input[aria-label^='Your name']").fill(to)
                page.keyboard().press("Enter")
              rename("Ana Luna")
              page.locator(".edit-in-place-text", new Page.LocatorOptions().setHasText("Ana Luna")).waitFor()
              rename("x" * 61)
              page.locator(".alert.bad").waitFor()
              val said = page.locator(".alert-text").textContent()
              Chromium.shot(page, "problem.png")
              page.getByLabel("Dismiss").click()
              page.locator(".alert").waitFor(gone)
              page.reload()
              page.locator(".edit-in-place-text", new Page.LocatorOptions().setHasText("Ana Luna")).waitFor()

              page.getByLabel("Topic").fill("Snow")
              page.getByText("Start it").click()
              page.getByText("Start Recording").click()
              page.getByText("Stop Recording").click()
              // The page's side only: joining the audio takes ffmpeg.
              page.route("**/segments", (r: Route) =>
                if r.request.method == "POST" then r.fulfill(new Route.FulfillOptions().setStatus(200).setContentType("application/json").setBody("{}"))
                else r.resume())
              page.getByText("Submit").click()
              page.waitForFunction("window.__bursts === 1")
              page.waitForTimeout(100)
              Chromium.shot(page, "sent.png")
              page.getByText("Uploading...").waitFor(gone)
              said
            }
          }
        yield assertTrue(seen.contains("1 to 60 characters"))
      }
    } @@ withDb,
  ) @@ TestAspect.withLiveClock
