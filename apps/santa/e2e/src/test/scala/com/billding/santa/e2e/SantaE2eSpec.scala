package com.billding.santa.e2e

import com.billding.platform.testkit.TestDatabase
import com.billding.platform.mail.Mailer
import com.billding.santa.*
import com.billding.platform.testkit.{Chromium, LocalServer}
import com.microsoft.playwright.{Browser, BrowserContext, Page}
import zio.*
import zio.http.*
import zio.test.*


/** The whole season in a real browser: an organizer starts an exchange, lists people, practices,
  * draws; then a giver sees their person, the recipient writes a wish list, and the giver sees it
  * and marks the gift bought. Real routes and a throwaway database (local Postgres); emails are
  * recorded, never sent. The gate isn't here, so each browser says who it is with the header the
  * gate would add. Screenshots in apps/santa/e2e/screenshots/.
  */
object SantaE2eSpec extends ZIOSpecDefault:
  private val Organizer = "org@example.com"
  private val people = List("Ana" -> "A", "Ben" -> "A", "Dee" -> "B", "Eli" -> "B")
  private def emailOf(name: String) = s"${name.toLowerCase}@example.com"

  private def as(browser: Browser, email: String, admin: Boolean = false): BrowserContext = Chromium.phone(browser, Some(email), admin)

  /** Answers the page's open question (platform/client's Dialog) and returns what it asked. */
  private def answer(page: Page, yes: Boolean): String =
    val dialog = page.locator("dialog.dialog")
    dialog.waitFor()
    val question = dialog.locator(".dialog-title").textContent()
    dialog.locator(if yes then ".button.primary, .button.danger" else ".button:not(.primary):not(.danger)").click()
    question

  def spec = suite("Secret Santa in a browser")(
    test("organize, draw, see your person, share wishes, mark it bought") {
      ZIO.scoped(
        for
          ds   <- TestDatabase.pool(SantaApp.Schema)
          mail <- Mailer.recording
          app  <- SantaApp.build(SantaStore(ds), Some(mail), "https://santa.example.com", SantaConfig.Spacing(0, 0))
          base <- LocalServer.serve(app)
          result <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              // The organizer starts an exchange and lists everyone.
              val org = as(browser, Organizer, admin = true).newPage()
              org.navigate(base)
              org.locator("#new-name").fill("Cousins")
              org.locator("#new-budget").fill("$50")
              org.getByText("Start it").click()
              org.waitForURL("**/organize/**")
              org.locator("#members").fill(people.map((n, h) => s"$n, ${emailOf(n)}, $h").mkString("\n"))
              org.getByText("Save people").click()
              org.getByText("Saved 4 people.").waitFor()
              // A never-pair, both ways, shows as two rules.
              org.locator("#never-giver").selectOption("ana@example.com")
              org.locator("#never-receiver").selectOption("dee@example.com")
              org.getByText("Add", new Page.GetByTextOptions().setExact(true)).click()
              org.getByText("Ana won't draw Dee").waitFor()
              val neverPairs = org.locator(".never-pairs li").count()
              // A practice draw, pairs hidden until asked for.
              org.getByText("Practice draw").click()
              org.locator(".practice").waitFor()
              val hiddenAtFirst = org.locator(".pairs").count() == 0
              org.getByText("Show the 4 pairs").click()
              val practicePairs = org.locator(".pairs li").count()
              Chromium.shot(org, "organizer-practice.png")
              // The real draw, confirmed by typing the name.
              org.locator("#confirm").fill("Cousins")
              org.getByText("Draw names and email everyone").click()
              org.locator(".status .person").first().waitFor()
              org.waitForFunction("() => document.querySelectorAll('.status .pill.good').length >= 0")
              Chromium.shot(org, "organizer-status.png")

              // Ana sees her person and writes her own list.
              val ana = as(browser, emailOf("Ana")).newPage()
              ana.navigate(base)
              ana.locator(".recipient-name").waitFor()
              val anaGivesTo = ana.locator(".recipient-name").textContent()
              val seasonShown = ana.locator(".season.live").textContent().contains("Secret Santa is on")
              // No list yet: write one, confirm, and see it as her Santa will, link and all.
              ana.getByText("Write my wish list").click()
              ana.locator(".my-wishes textarea").fill("Wool socks\nA good mystery novel, like https://example.com/book.")
              var anaAsked = List.empty[String]
              ana.getByText("Save", new Page.GetByTextOptions().setExact(true)).click()
              anaAsked = answer(ana, yes = true) :: anaAsked
              ana.getByText("Saved. Your Santa has been emailed.").waitFor()
              val anaViewLink = ana.locator(".my-wishes .wishes a[href='https://example.com/book']").count() == 1
              // Edit, change nothing, save: it just closes, with no question.
              ana.getByText("Edit", new Page.GetByTextOptions().setExact(true)).click()
              ana.getByText("Save", new Page.GetByTextOptions().setExact(true)).click()
              ana.getByText("Edit", new Page.GetByTextOptions().setExact(true)).waitFor()
              if ana.locator("dialog.dialog").count() > 0 then anaAsked = "unexpected" :: anaAsked
              val anaFlowOk = anaViewLink && anaAsked == List("Save your wish list? Your Santa will see it right away, and we'll email them that it's in.")
              Chromium.shot(ana, "participant.png")

              // Whoever has Ana sees her list (its link tappable) and marks the gift bought, after confirming.
              var linkOk = false
              var cancelledKept = false
              var boughtBurst = false
              val giver = people.map(_._1).filter(_ != "Ana").find { n =>
                val p = as(browser, emailOf(n)).newPage()
                Chromium.countBursts(p)
                p.navigate(base)
                p.locator(".recipient-name").waitFor()
                val mine = p.locator(".recipient-name").textContent() == "Ana"
                if mine then
                  p.getByText("Wool socks").waitFor()
                  linkOk = p.locator(".wishes a[href='https://example.com/book']").count() == 1 &&
                    p.locator(".wishes").textContent().contains("A good mystery novel, like https://example.com/book.")
                  // The first "I bought it" is cancelled at the confirmation; the second is accepted.
                  var asked = List.empty[String]
                  p.getByText("I bought it").click()
                  asked = answer(p, yes = false) :: asked
                  p.waitForTimeout(300)
                  cancelledKept = Chromium.bursts(p) == 0 && p.getByText("I bought it").isVisible && asked.exists(_.contains("Mark your gift for Ana as bought?"))
                  p.getByText("I bought it").click()
                  answer(p, yes = true)
                  p.getByText("✓ Bought (undo)").waitFor()
                  p.getByText("1 of 4 wish lists in · 1 of 4 gifts bought", new Page.GetByTextOptions().setExact(false)).waitFor()
                  boughtBurst = Chromium.bursts(p) == 1 && Chromium.pops(p) == 1
                  Chromium.shot(p, "giver.png")
                mine
              }
              (hiddenAtFirst, practicePairs, anaGivesTo, giver, neverPairs, seasonShown, linkOk, cancelledKept && boughtBurst, anaFlowOk)
            }
          }
          (hiddenAtFirst, practicePairs, anaGivesTo, giver, neverPairs, seasonShown, linkOk, cancelledKept, anaFlowOk) = result
          letters <- mail.sent.get
          status  <- SantaStore(ds).home(emailOf(giver.getOrElse("Ana")), java.time.LocalDate.now(SantaApp.Zone))
        yield assertTrue(
          hiddenAtFirst, practicePairs == 4,
          anaGivesTo != "Ana", anaGivesTo != "Dee", giver.isDefined, neverPairs == 2, seasonShown, linkOk, cancelledKept, anaFlowOk,
          letters.count(_._2.contains("assignment")) == 4,
          status.head.draws.head.bought,
        )
      )
    },
  ) @@ TestAspect.withLiveClock @@ TestAspect.timeout(3.minutes) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore)
