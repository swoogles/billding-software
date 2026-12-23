package com.billding.sayings

import com.billding.platform.hosting.SignedInUser
import com.billding.platform.testkit.{Chromium, LocalServer, TestDatabase}
import com.microsoft.playwright.{Browser, Locator, Page}
import com.microsoft.playwright.options.{FilePayload, WaitForSelectorState}
import zio.*
import zio.test.*

import java.nio.file.Files
import scala.jdk.CollectionConverters.*

/** Sayings on a phone, through the real server: a family started, a saying with a photo written
  * down and deleted, and someone joining by invite.
  */
object SayingsE2eSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  /** A one-pixel PNG. */
  private val Photo = java.util.Base64.getDecoder.decode(
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==")

  /** Signed in, and `granted` the app if they may start a family. */
  private def phone(browser: Browser, base: String, email: String, granted: Boolean): Page =
    val context = Chromium.phone(browser, Some(email))
    if granted then
      context.setExtraHTTPHeaders(Map(SignedInUser.HeaderName -> email, SignedInUser.GrantedHeader -> "true").asJava)
    val page = context.newPage()
    page.setDefaultTimeout(8000)
    Chromium.countBursts(page)
    page.navigate(base)
    page

  private def gone(it: Locator): Unit = it.waitFor(new Locator.WaitForOptions().setState(WaitForSelectorState.DETACHED))

  def spec = suite("Sayings on a phone")(
    test("start a family, write a saying down with a photo, invite someone, delete it") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool("sayings")
          dir    <- ZIO.attemptBlocking(Files.createTempDirectory("sayings-e2e"))
          base   <- LocalServer.serveAt(url => ZIO.succeed(Api(SayingsStore(ds, com.billding.platform.hosting.FileStore.folder(dir)), FamilyStore(ds), url).routes))
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val ana = phone(browser, base, "ana@example.com", granted = true)
              ana.getByLabel("Your family's name").fill("The Lunas")
              ana.getByLabel("Kid's name").fill("Sol")
              ana.getByText("Start our family's sayings").click()
              ana.getByText("Sol's sayings").first().waitFor()

              ana.getByText("Nothing written down yet.").waitFor()
              // The name on what's written: Escape leaves it, Enter keeps it.
              def rename(to: String, key: String) =
                ana.locator("button[aria-label^='Your name']").click()
                ana.locator("input[aria-label^='Your name']").fill(to)
                ana.keyboard().press(key)
              rename("Nobody", "Escape")
              ana.getByText("Writing under your account's name").waitFor()
              rename("Mama", "Enter")
              ana.locator(".edit-in-place-text", new Page.LocatorOptions().setHasText("Mama")).waitFor()
              val early = ana.locator(".error").count()
              ana.locator("textarea").fill("The moon is following us.")
              ana.locator("input[type=file]").setInputFiles(new FilePayload("moon.png", "image/png", Photo))
              ana.locator("button.save").click()
              ana.getByText("Saved", new Page.GetByTextOptions().setExact(true)).waitFor()
              ana.locator("img[src*='photo']").first().waitFor()
              ana.getByText("written by Mama").first().waitFor()
              ana.waitForFunction("window.__bursts === 1")
              Chromium.shot(ana, "home.png")

              // From the archive, next time: a swipe either way asks for another one.
              ana.reload()
              ana.locator(".swipe-card").waitFor()
              Chromium.shot(ana, "archive.png")
              ana.waitForResponse("**/random*", () => Chromium.swipe(ana, ana.locator(".swipe-card"), -0.45))
              ana.waitForTimeout(400)

              ana.getByLabel("Family settings").click()
              ana.getByText("Invite someone to the family").click()
              val link = ana.locator(".linkbox code").textContent()
              Chromium.shot(ana, "settings.png")

              // Someone else, with the link; then the same link again, which is used up.
              val ben = phone(browser, link, "ben@example.com", granted = false)
              ben.locator("button.save").click()
              ben.getByText("Sol's sayings").first().waitFor()
              val cal = phone(browser, link, "cal@example.com", granted = false)
              cal.getByText("already been used").waitFor()

              ana.navigate(base)
              ana.locator(".see-all").click()
              ana.getByText("The moon is following us.").first().waitFor()
              ana.locator(".card a.link").first().click()
              ana.locator("dialog button", new Page.LocatorOptions().setHasText("Delete")).click()
              gone(ana.getByText("The moon is following us."))
              early + ana.locator(".error").count()
            }
          }
        yield assertTrue(result == 0)
      }
    } @@ withDb,
  )
