package crestedbutte.e2e

import com.microsoft.playwright.Page
import com.microsoft.playwright.options.WaitForSelectorState
import zio.test.*

import E2ESupport.*

/** Locks in the core PWA persistence behaviour: a saved trip survives a full
  * page reload (localStorage-backed), restoring both its segment and its name.
  *
  * Run with: `sbt cbbusE2e/test`
  */
object SavePlanPersistenceSpec extends ZIOSpecDefault:
  private val TripName = "E2E Regression Trip"

  def spec = suite("save + persistence")(
    test("a server-encoded trip becomes the current draft and survives a reload without the link") {
      import crestedbutte.{Location, Plan, RTA, UrlEncoding}
      val leg = RTA.Northbound.fullSchedule.routeWithTimes.legs.head
        .segmentFrom(Location.RecCenter, Location.MountaineerSquare).get
      val encoded = UrlEncoding.encode(Plan(List(leg)))
      withApp { (page, baseUrl) =>
        page.navigate(s"$baseUrl$FrozenTimeUrl&plan=$encoded")
        def hasTrip = pollUntil(page) {
          val text = page.locator(PlannedSegment).allTextContents().toString
          text.contains("Rec Center") && text.contains("Mountaineer Square")
        }
        val imported = hasTrip
        val consumed = !page.url().contains("plan=")
        page.reload()
        val restored = hasTrip
        assertTrue(imported, consumed, restored)
      }
    },
    test("an assistant's add=1 link adds its trip to today's draft instead of replacing it, once") {
      import crestedbutte.{Location, Plan, RTA, UrlEncoding}
      val legs = RTA.Northbound.fullSchedule.routeWithTimes.legs
      val first = UrlEncoding.encode(Plan(List(legs.head.segmentFrom(Location.RecCenter, Location.MountaineerSquare).get)))
      val second = UrlEncoding.encode(Plan(List(legs(3).segmentFrom(Location.RecCenter, Location.MountaineerSquare).get)))
      withApp { (page, baseUrl) =>
        page.navigate(s"$baseUrl$FrozenTimeUrl&plan=$first")
        val one = pollUntil(page)(plannedSegmentCount(page) == 1)
        page.navigate(s"$baseUrl$FrozenTimeUrl&plan=$second&add=1")
        val two = pollUntil(page)(plannedSegmentCount(page) == 2)
        val consumed = !page.url().contains("add=")
        page.navigate(s"$baseUrl$FrozenTimeUrl&plan=$second&add=1")
        val stillTwo = pollUntil(page)(plannedSegmentCount(page) == 2) && { page.waitForTimeout(500); plannedSegmentCount(page) == 2 }
        assertTrue(one, two, consumed, stillTwo)
      }
    },
    test("tapping the unsaved trip name saves it (one-tap save)") {
      withApp { (page, baseUrl) =>
        loadSelector(page, baseUrl)
        planSingleSegment(page)

        // The unsaved name is a direct save target — no menu needed.
        page.waitForSelector(
          ".bottom-bar-name--tappable",
          new Page.WaitForSelectorOptions().setTimeout(8000),
        )
        page.locator(".bottom-bar-name--tappable").click()
        page.waitForSelector(
          ".bottom-bar-name-input",
          new Page.WaitForSelectorOptions().setTimeout(8000),
        )
        page.locator(".bottom-bar-name-input").fill("Tapped Trip")
        page.locator(".bottom-bar-save-btn").click()

        val saved =
          pollUntil(page)(
            Option(page.querySelector(".bottom-bar-name"))
              .map(_.textContent().trim)
              .contains("Tapped Trip"),
          )
        // Once saved, the name is no longer a save target.
        val noLongerTappable =
          pollUntil(page)(page.querySelector(".bottom-bar-name--tappable") == null)

        assertTrue(saved, noLongerTappable)
      }
    },
    test("a saved trip is restored after a full page reload") {
      withApp { (page, baseUrl) =>
        loadSelector(page, baseUrl)
        planSingleSegment(page)

        // Save via the bottom bar: open the menu (▼), choose "Save trip",
        // enter a name, and confirm.
        page.waitForSelector(
          ".bottom-bar-menu-btn",
          new Page.WaitForSelectorOptions().setTimeout(8000),
        )
        page.locator(".bottom-bar-menu-btn").click()
        page.getByText("Save trip").click()
        page.waitForSelector(
          ".bottom-bar-name-input",
          new Page.WaitForSelectorOptions().setTimeout(8000),
        )
        page.locator(".bottom-bar-name-input").fill(TripName)
        page.locator(".bottom-bar-save-btn").click()

        // Saved state shows the name (no longer "Unsaved Trip").
        val savedShowsName =
          pollUntil(page)(
            Option(page.querySelector(".bottom-bar-name"))
              .map(_.textContent().trim)
              .contains(TripName),
          )

        // Reload WITHOUT clearing storage — the saved plan should come back.
        navigate(page, baseUrl)
        page.waitForSelector(
          PlannedSegment,
          new Page.WaitForSelectorOptions()
            .setState(WaitForSelectorState.ATTACHED)
            .setTimeout(10000),
        )

        val segmentsAfterReload = plannedSegmentCount(page)
        val nameAfterReload =
          pollUntil(page)(
            Option(page.querySelector(".bottom-bar-name"))
              .map(_.textContent().trim)
              .contains(TripName),
          )

        assertTrue(
          savedShowsName,
          segmentsAfterReload == 1,
          nameAfterReload,
        )
      }
    },
  )
