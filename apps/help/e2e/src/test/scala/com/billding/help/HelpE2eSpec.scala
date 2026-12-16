package com.billding.help

import com.billding.platform.db.TestDatabase
import com.billding.platform.hosting.AppContext
import com.billding.platform.testkit.{Chromium, LocalServer}
import com.microsoft.playwright.Page
import java.nio.file.Paths
import com.microsoft.playwright.options.FilePayload
import java.util.Base64
import zio.*
import zio.http.*
import zio.test.*

object HelpE2eSpec extends ZIOSpecDefault:
  def spec = test("two taps, a personal card, contacts, reminder, word editing and undo on a phone") {
    ZIO.scoped {
      for
        ds <- TestDatabase.pool(HelpApp.Schema)
        routes <- HelpApp.build(ds, Vault(new Array[Byte](32)), AppContext("http://localhost"))
        // LocalServer picks its port only after routes are built.
        base <- LocalServer.serve(routes.transform(_.contramap[Request](_.removeHeader("Origin").addHeader("Origin", "http://localhost"))))
        result <- ZIO.attemptBlocking {
          Chromium.use { browser =>
            val page = Chromium.phone(browser, Some("example@example.com")).newPage()
            page.setDefaultTimeout(6000)
            def tap(label: String) = page.locator("text=\"" + label + "\"").first().click()
            def shot(name: String) =
              page.screenshot(new Page.ScreenshotOptions().setPath(Paths.get("test-output", name + ".png")))
            def gear() = page.locator(".settings-open").click()
            def plus() = page.locator(".bottom-tab-create").click()
            page.navigate(base)
            page.locator(".choice").first().waitFor()
            shot("start")
            val four = page.locator(".choice").count()
            plus()
            tap("Write a card")
            page.locator("textarea").fill("Make a cup of tea.")
            page.locator("select").selectOption("1")
            tap("Save card")
            page.getByText("Make a cup of tea.").waitFor()
            tap("Check in")
            tap("Uneasy")
            shot("words")
            tap("Worried")
            page.locator(".answer .quote").getByText("Make a cup of tea.").waitFor()
            shot("saved")
            tap("Done")
            gear()
            tap("Add a friend")
            page.getByLabel("Name").fill("Sam")
            page.getByLabel("Phone number").fill("+1 (202) 555-0134")
            tap("Save friend")
            page.getByText("Sam").waitFor()
            tap("Reminder time")
            page.locator("input[type=time]").fill("09:15")
            tap("Only while Help is open")
            page.locator(".sheet--open").last().waitFor(new com.microsoft.playwright.Locator.WaitForOptions()
              .setState(com.microsoft.playwright.options.WaitForSelectorState.HIDDEN))
            page.reload()
            page.locator(".choice").first().waitFor()
            plus()
            page.locator(".sheet--open").getByText("Call a friend").click()
            val tel = page.locator("a[href^='tel:']").getAttribute("href")
            page.locator(".sheet--open .sheet-close").click()
            gear()
            page.getByText("09:15").waitFor()
            page.locator(".word-groups button").first().click()
            page.getByLabel("Word 1").fill("Content")
            tap("Save words")
            page.locator(".choice").first().click()
            tap("Content")
            tap("Undo check-in")
            page.locator(".choice").first().waitFor()
            tap("History")
            page.locator("main strong").first().waitFor()
            val history = page.locator("main").innerText()
            tap("Files")
            tap("Upload a PDF")
            page.locator("input[type=file]").setInputFiles(new FilePayload("demo.pdf", "application/pdf", Base64.getDecoder.decode(HelpSpec.pdf())))
            tap("Upload")
            tap("A short sample sentence.")
            tap("Save card")
            page.locator("main [aria-label='demo.pdf']").waitFor()
            tap("Files")
            tap("Add highlight")
            tap("Another sample sentence.")
            tap("Save card")
            page.locator("main [aria-label='demo.pdf']").nth(1).waitFor()
            page.navigate(base + "/#daily")
            page.locator(".daily").waitFor()
            tap("Dismiss")
            page.setViewportSize(320, 568)
            tap("Check in")
            page.locator(".choice").first().waitFor()
            val fits = page.evaluate("document.body.scrollWidth <= innerWidth && document.querySelector('.choices').getBoundingClientRect().bottom < document.querySelector('nav').getBoundingClientRect().top")
            shot("small")
            assertTrue(four == 4, tel == "tel:+12025550134", history.contains("Worried"), !history.contains("Content"), fits == true)
          }
        }
      yield result
    }
  } @@ TestAspect.withLiveClock @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore)
