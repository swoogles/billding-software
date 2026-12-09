package crestedbutte

import com.billding.platform.client.Pwa
import com.billding.time.WallTime

import java.time.{LocalTime, ZoneId}
import java.time.format.DateTimeFormatter
import scala.concurrent.Future

/** The departure alert: a notification with the plan's next departure, shown through the
  * platform's service worker (`Pwa.Notifications`), so tapping it brings the app back.
  */
object NotificationCountdown {
  private val Tag = "bus-departure"

  /** Request notification permission if not already granted or denied. */
  def requestPermissionIfNeeded(): Unit =
    Pwa.Notifications.allow()

  /** Check if we have permission to show notifications. */
  def hasPermission: Boolean =
    Pwa.Notifications.permission == "granted"

  /** Whether to offer the alert at all; see [[BrowserCapabilities]] for why not on Safari iOS. */
  def isSupported: Boolean =
    BrowserCapabilities.supportsNotificationTagReplacement

  /** Shows the next departure in `plan`, if it has one still to come today. */
  def startCountdownNotifications(plan: Plan): Future[Unit] =
    val now = WallTime(LocalTime.now(ZoneId.of("America/Denver")).format(DateTimeFormatter.ofPattern("HH:mm")))
    plan.routeSegments.find(_.s.t.isAfter(now)) match
      case Some(segment) =>
        // The departure time itself, not a countdown: browsers don't reliably update one in place.
        Pwa.Notifications.show(
          title = "Bus Reminder",
          body = s"${segment.s.t.toDumbAmericanString} - Bus departs from ${segment.start.l.name}",
          tag = Tag,
        )
      case None => Future.unit

  /** Takes the alert away. */
  def stopCountdownNotifications(): Future[Unit] =
    Pwa.Notifications.close(Tag)

  /** The plan changed: show its next departure instead. */
  def updatePlan(plan: Plan): Future[Unit] =
    startCountdownNotifications(plan)
}
