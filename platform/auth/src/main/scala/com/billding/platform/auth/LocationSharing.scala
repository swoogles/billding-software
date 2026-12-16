package com.billding.platform.auth

import com.billding.platform.hosting.{HostConfig, SignedInUser}
import java.time.Instant
import zio.*
import zio.http.*
import zio.json.*

/** Volatile, account-scoped sharing on the single host. A new share or clear rotates the
  * version so stale pages, in-flight updates and account changes can't revive sharing.
  */
private[auth] final class LocationSharing:
  import LocationSharing.*

  private var slots = Map.empty[String, Slot]

  def latest(owner: String, now: Long): Option[Fix] = synchronized {
    slots.get(owner).flatMap(_.fix).filter(_.expiresAt.getEpochSecond > now)
  }

  private def sweep(now: Long): Unit = synchronized {
    slots = slots.collect {
      case (owner, s) if s.until > now => owner -> s.copy(fix = latest(owner, now))
    }
  }

  private def open(owner: String, now: Long): Slot = synchronized {
    val s = slots.get(owner).filter(_.until > now).getOrElse(Slot(Signer.randomNonce(), now + 3600))
    val current = s.copy(fix = latest(owner, now))
    slots = slots.updated(owner, current)
    current
  }

  private def change(owner: String, version: String, action: String, point: Option[Point], now: Long): Response = synchronized {
    // Clearing must win even if another tab just saved a new fix or an upload is in flight.
    slots.get(owner).filter(s => (if action == "clear" then s.clearKey else s.version) == version && s.until > now) match
      case None => Response.status(Status.Conflict)
      case Some(old) =>
        def save(s: Slot): Response =
          slots = slots.updated(owner, s)
          Web.json(Receipt(s.version, s.until, s.periodic, s.fix.map(_.expiresAt)).toJson)
        action match
          case "clear" => save(old.copy(version = Signer.randomNonce(), until = now + 3600, periodic = false, fix = None))
          case "once" | "start" | "update" =>
            if action == "update" && !old.periodic then Response.status(Status.Conflict)
            else point.filter(_.valid(now)) match
              case None => Response.status(Status.BadRequest)
              case Some(p) =>
                val s = if action == "update" then old else old.copy(version = Signer.randomNonce(), until = now + 3600, periodic = action == "start")
                val expires = math.min(s.until, math.min(now, p.captured) + 600)
                save(s.copy(fix = Some(Fix(p.latitude, p.longitude, p.accuracy, Instant.ofEpochSecond(p.captured), Instant.ofEpochSecond(expires)))))
          case _ => Response.status(Status.BadRequest)
  }

  def start(host: HostConfig): ZIO[Scope, Nothing, Routes[Any, Response]] =
    def now = Clock.instant.map(_.getEpochSecond)
    val cleanup = (ZIO.sleep(30.seconds) *> now.map(sweep)).forever
    cleanup.forkScoped.as(Routes(
      Method.GET / "auth" / "location" -> handler((r: Request) => SignedInUser.email(r) match
        case None => ZIO.succeed(Response.status(Status.Unauthorized))
        case Some(owner) => now.map(t => page(owner, open(owner, t), host))),
      Method.POST / "api" / "location" / string("action") -> handler((action: String, r: Request) =>
        (SignedInUser.email(r), r.headers.get("X-Location-Version")) match
          case (Some(owner), Some(version)) if r.headers.get("Origin").contains(host.publicUrl("")) =>
            for
              body <- r.body.asString.orElseSucceed("")
              t <- now
            yield change(owner, version, action, body.fromJson[Point].toOption, t)
          case _ => ZIO.succeed(Response.status(Status.Forbidden))),
    ))

private[auth] object LocationSharing:
  final case class Point(latitude: Double, longitude: Double, accuracy: Double, captured: Long) derives JsonDecoder:
    def valid(now: Long): Boolean =
      math.abs(latitude) <= 90 && math.abs(longitude) <= 180 && accuracy.isFinite && accuracy >= 0 &&
        captured >= now - 60 && captured <= now + 5

  final case class Fix(latitude: Double, longitude: Double, accuracyMeters: Double, capturedAt: Instant, expiresAt: Instant) derives JsonEncoder
  final case class Slot(version: String, until: Long, periodic: Boolean = false, fix: Option[Fix] = None,
    clearKey: String = Signer.randomNonce())
  final case class Receipt(version: String, until: Long, periodic: Boolean, expiresAt: Option[Instant]) derives JsonEncoder

  private lazy val script = scala.util.Using.resource(
    scala.io.Source.fromResource("location-sharing.js"))(_.mkString)

  private def page(owner: String, slot: Slot, host: HostConfig): Response =
    Web.page("Location sharing",
      s"""<p>Signed in as <strong>${Web.escape(owner)}</strong></p>
         |<p>Share your precise location with your authorized agents. Only the latest fix is kept
         |in server memory. It expires after 10 minutes or when the session ends.</p>
         |<p class="notice" role="status" id="status" data-version="${slot.version}" data-clear="${slot.clearKey}"
         | data-expires="${slot.fix.fold("")(_.expiresAt.toString)}" data-until="${slot.until}"></p>
         |<p id="reload" hidden><a href="/auth/location">Reload sharing controls</a></p>
         |<form id="controls">
         |<button type="button" id="once">Share once</button>
         |<button type="button" id="start">Share for 1 hour</button>
         |<button type="button" id="clear">Stop and clear location</button>
         |</form>
         |<p class="muted">One-hour sessions update every two minutes while this page is visible. Updates pause
         |when you switch apps or lock your phone. Closing or reloading this page ends updates from this tab.</p>
         |<p class="muted">Choose “Read my latest precise location” when connecting your agent to Billding Software.
         |Agents may keep information they already received.</p>
         |<a class="button" href="${Web.escape(host.publicUrl("bus"))}/">CB Buses</a>
         |<a class="button" href="/">All apps</a>
         |<script>$script</script>""".stripMargin)
      .addHeader("Referrer-Policy", "no-referrer")
      .addHeader("Permissions-Policy", "geolocation=(self)")
