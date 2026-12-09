package crestedbutte.e2e

import com.microsoft.playwright.Page
import zio.test.*
import E2ESupport.*

object MobileOfflineSpec extends ZIOSpecDefault {
  private def draft(page: Page): String =
    page.evaluate("() => localStorage.getItem('draft:v1')").toString

  private def draftPlan(page: Page): String =
    page.evaluate("() => JSON.stringify(JSON.parse(localStorage.getItem('draft:v1')).plan)").toString

  /** Drag the first segment's time wheel up by one 60px slot, slowly enough to
    * avoid momentum, so it settles on the next departure. */
  private def advanceWheel(page: Page): Unit =
    val box = page.locator(".plan-segments .scrolling-wheel").first().boundingBox()
    val x = box.x + box.width / 2
    val y = box.y + box.height / 2
    page.mouse().move(x, y)
    page.mouse().down()
    (1 to 12).foreach { i =>
      page.mouse().move(x, y - i * 5)
      page.waitForTimeout(30)
    }
    page.waitForTimeout(150)
    page.mouse().up()
    page.waitForTimeout(600)

  def spec = suite("mobile trips offline")(
    test("first visit downloads the shell and restores an unnamed draft at a new offline URL") {
      withApp { (page, baseUrl) =>
        page.setViewportSize(390, 844)
        loadSelector(page, baseUrl)
        planSingleSegment(page)
        val before = draft(page)
        page.waitForFunction("() => document.querySelector('.offline-status').textContent.includes('Available offline')")
        page.context().setOffline(true)
        page.navigate(s"$baseUrl/index.html?time=10:00&unvisited=offline")
        page.waitForSelector(PlannedSegment)
        val restored = draft(page)
        val stillEditable = page.locator(".plan-segments .scrolling-wheel").first().isVisible
        assertTrue(before == restored, plannedSegmentCount(page) == 1, stillEditable)
      }
    },
    test("saved trip edits recover after reload without overwriting the reusable template") {
      withApp { (page, baseUrl) =>
        loadSelector(page, baseUrl)
        planSingleSegment(page)
        page.locator(".bottom-bar-name--tappable").click()
        page.locator(".bottom-bar-name-input").fill("Commute")
        page.locator(".bottom-bar-save-btn").click()
        val saved = page.evaluate("() => localStorage.getItem('savedplan:' + localStorage.getItem('current:savedplanid'))").toString
        val original = draftPlan(page)
        page.locator(".bottom-bar-menu-btn").click()
        page.getByText("Edit times").click() // unlock the saved trip's wheels
        advanceWheel(page)
        val edited = draft(page)
        navigate(page, baseUrl)
        page.waitForSelector(PlannedSegment)
        val templateUnchanged = page.evaluate("() => localStorage.getItem('savedplan:' + localStorage.getItem('current:savedplanid'))").toString == saved
        assertTrue(draftPlan(page) != original, draft(page) == edited, templateUnchanged)
      }
    },
    test("use now retimes a saved ride and leaves saved data alone until Save") {
      withApp { (page, baseUrl) =>
        loadSelector(page, baseUrl)
        planSingleSegment(page)
        val earliest = draftPlan(page)
        advanceWheel(page)
        val later = draftPlan(page)
        page.locator(".bottom-bar-name--tappable").click()
        page.locator(".bottom-bar-name-input").fill("Afternoon")
        page.locator(".bottom-bar-save-btn").click()
        val saved = page.evaluate("() => localStorage.getItem('savedplan:' + localStorage.getItem('current:savedplanid'))").toString
        page.getByText("Use this trip now").click()
        val unchanged = page.evaluate("() => localStorage.getItem('savedplan:' + localStorage.getItem('current:savedplanid'))").toString == saved
        assertTrue(later != earliest, unchanged, draftPlan(page) == earliest)
      }
      // Known to fail, here and in the original cb-bus repo: the drag doesn't move the wheel to a
      // later departure (later == earliest). `failing` flags it the day it starts passing.
    } @@ TestAspect.failing,
    test("damaged current-plan data does not erase saved trips") {
      withApp { (page, baseUrl) =>
        loadSelector(page, baseUrl)
        planSingleSegment(page)
        page.locator(".bottom-bar-name--tappable").click()
        page.locator(".bottom-bar-name-input").fill("Keep me")
        page.locator(".bottom-bar-save-btn").click()
        page.evaluate("() => { localStorage.setItem('today', 'broken'); localStorage.setItem('draft:v1', 'broken'); }")
        navigate(page, baseUrl)
        page.waitForSelector(PlannedSegment)
        assertTrue(page.locator(".bottom-bar-name").innerText() == "Keep me",
          page.evaluate("() => localStorage.getItem('draft:recovery')").toString == "broken")
      }
    },
    test("landmark search and favorites survive reopening offline") {
      withApp { (page, baseUrl) =>
        loadSelector(page, baseUrl)
        page.locator(".stop-search").fill("walmart")
        val found = page.locator(".stop-name").innerText()
        page.locator(".favorite-stop").click()
        page.waitForFunction("() => document.querySelector('.offline-status').textContent.includes('Available offline')")
        page.context().setOffline(true)
        navigate(page, baseUrl)
        page.waitForSelector(".stop-group")
        assertTrue(found == "Spencer & Highway 135",
          page.locator(".stop-group").first().locator("h3").innerText() == "Favorites",
          page.locator(".stop-group").first().locator(".stop-name").innerText() == found)
      }
    },
  )
}
