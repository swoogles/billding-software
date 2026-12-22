package crestedbutte

import com.billding.platform.client.Pwa
import com.billding.time.WallTime
import org.scalajs.dom

import java.time.{LocalTime, ZoneId}
import java.time.format.DateTimeFormatter
import scala.scalajs.js

/** The departure alert: a notification with the plan's next departure, shown through the
  * platform's service worker (`Pwa.Notifications`), so tapping it brings the app back.
  */
object DepartureAlert:
  /** Not in Safari on iOS, which adds a notification where it's asked to replace the last one
    * (https://github.com/mdn/browser-compat-data/issues/19318).
    */
  def isSupported: Boolean =
    val browser = dom.window.navigator
    val agent   = browser.userAgent
    val safariOnIOS = List("iPhone", "iPad", "iPod").exists(agent.contains) && agent.contains("Safari") &&
      !List("Chrome", "CriOS", "FxiOS").exists(agent.contains)
    !js.isUndefined(js.Dynamic.global.window.Notification) && !js.isUndefined(browser.asInstanceOf[js.Dynamic].serviceWorker) && !safariOnIOS

  /** The next departure in `plan`, if it has one still to come today. */
  def show(plan: Plan): Unit =
    val now = WallTime(LocalTime.now(ZoneId.of("America/Denver")).format(DateTimeFormatter.ofPattern("HH:mm")))
    plan.routeSegments.find(_.s.t.isAfter(now)).foreach { ride =>
      // The departure time itself, not a countdown: browsers don't reliably update one in place.
      Pwa.Notifications.show(
        title = "Bus Reminder",
        body = s"${ride.s.t.toDumbAmericanString} - Bus departs from ${ride.start.l.name}",
        tag = "bus-departure",
      )
    }
