package crestedbutte.e2e

import com.microsoft.playwright.Page
import crestedbutte.*
import zio.test.*
import E2ESupport.*

/** Fingers on a planned ride: platform/client's Wheel, SwipeAway and Glide. */
object GesturesSpec extends ZIOSpecDefault:
  private val out = List(RTA.Northbound.fullSchedule, RTA.Southbound.fullSchedule)
    .flatMap(_.routeWithTimes.legs.flatMap(_.segmentFrom(Location.RecCenter, Location.MountaineerSquare)))(5)

  /** One finger on `selector`, from its middle plus (0, y) to that plus `dx`, `dy`. */
  private def finger(page: Page, selector: String, y: Int, dx: Int, dy: Int): Unit =
    page.evaluate(
      """async ([selector, y, dx, dy]) => {
        |  const el = document.querySelector(selector), r = el.getBoundingClientRect();
        |  const x0 = r.left + r.width / 2, y0 = r.top + r.height / 2 + y;
        |  const send = (type, x, y) => {
        |    const t = new Touch({ identifier: 1, target: el, clientX: x, clientY: y });
        |    el.dispatchEvent(new TouchEvent(type, { bubbles: true, cancelable: true, touches: type === 'touchend' ? [] : [t], changedTouches: [t] }));
        |  };
        |  send('touchstart', x0, y0);
        |  for (let i = 1; i <= 10 && (dx || dy); i++) { await new Promise(requestAnimationFrame); send('touchmove', x0 + dx * i / 10, y0 + dy * i / 10); }
        |  await new Promise(f => setTimeout(f, 60));
        |  send('touchend', x0 + dx, y0 + dy);
        |}""".stripMargin, java.util.List.of(selector, y, dx, dy)): Unit
    page.waitForTimeout(500)

  private def times(page: Page): String =
    page.evaluate("JSON.parse(localStorage.getItem(Object.keys(localStorage).find(k => /draft/.test(k)))).plan.l.map(r => JSON.stringify(r.s)).join()").toString

  /** `value` once it's as wanted, or as it is after 4 seconds: a flick coasts, and a deleted ride closes up. */
  private def soon[A](page: Page, value: => A)(wanted: A => Boolean): A =
    Iterator.continually(value).zipWithIndex.map { (v, i) => if !wanted(v) then page.waitForTimeout(100); (v, i) }
      .find((v, i) => wanted(v) || i >= 40).get._1

  private def planned[A](body: Page => A): A = withApp { (page, url) =>
    page.setDefaultTimeout(8000)
    page.navigate(s"$url/?time=08:00&plan=${UrlEncoding.encode(Plan(List(out)))}")
    page.locator(PlannedSegment).waitFor()
    page.waitForTimeout(500)
    body(page)
  }

  def spec = suite("Fingers on a ride")(
    test("a tap below the middle picks the next time, and a drag up turns the wheel") {
      planned { page =>
        val first = times(page)
        finger(page, ".wheel", y = 60, 0, 0)
        val tapped = times(page)
        finger(page, ".wheel", y = 0, 0, -120)
        assertTrue(tapped != first, soon(page, times(page))(_ != tapped) != tapped, plannedSegmentCount(page) == 1)
      }
    },
    test("a short swipe springs back; a long one deletes the ride, and Undo returns it") {
      planned { page =>
        val first = times(page)
        finger(page, ".wheel", y = 0, -60, 0)
        val short = (plannedSegmentCount(page), times(page), page.locator(".plan-segments_row").evaluate("e => e.style.transform").toString)
        finger(page, ".wheel", y = 0, -220, 0)
        val long = soon(page, plannedSegmentCount(page))(_ == 0)
        page.getByText("Undo last trip change").click()
        page.locator(PlannedSegment).waitFor()
        assertTrue(short == (1, first, "translateX(0px)"), long == 0, times(page) == first)
      }
    },
  )
