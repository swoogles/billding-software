package com.billding.platform.auth

import com.billding.platform.hosting.{HostConfig, SignedInUser}
import java.time.Instant
import zio.*
import zio.http.*
import zio.json.*

/** Volatile, account-scoped sharing on the single host. A new share or clear rotates the
  * version so stale pages, in-flight updates and account changes can't revive sharing.
  */
private[auth] final class LocationSharing(identities: IdentityStore):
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

  private def change(owner: String, version: String, action: String, point: Option[Point], now: Long,
                     secure: Boolean): Task[Response] =
    val slot = synchronized(slots.get(owner))
    slot.filter(s => (if action == "clear" then s.clearKey else s.version) == version && s.until > now) match
      case None => ZIO.succeed(Response.status(Status.Conflict))
      case Some(old) =>
        def save(s: Slot): Response = synchronized {
          slots = slots.updated(owner, s)
          Web.json(Receipt(s.version, s.until, s.periodic, s.fix.map(_.expiresAt)).toJson)
        }
        // Consent changes, refreshes and stops are serialized. Older tabs cannot reinstate a cleared device.
        def replace(s: Slot): Task[Response] =
          val device = Option.when(action == "always")(Signer.randomNonce())
          identities.setLocationDevice(owner, device.map(Signer.pkceChallenge)).map { _ =>
            save(s).addCookie(device.fold(Web.clearCookie(DeviceCookie, secure))(deviceCookie(_, secure)))
          }
        action match
          case "clear" => replace(old.copy(version = Signer.randomNonce(), until = now + 3600, periodic = false, fix = None))
          case "once" | "start" | "update" | "always" | "refresh" =>
            if action == "update" && !old.periodic then ZIO.succeed(Response.status(Status.Conflict))
            else point.filter(_.valid(now)) match
              case None => ZIO.succeed(Response.status(Status.BadRequest))
              case Some(p) if action == "refresh" && old.fix.exists(_.capturedAt.getEpochSecond > p.captured) =>
                ZIO.succeed(Response.status(Status.Conflict))
              case Some(p) =>
                val s = action match
                  case "refresh" => old.copy(until = now + 3600)
                  case "update" => old
                  case _ => old.copy(version = Signer.randomNonce(), until = now + 3600, periodic = action == "start")
                val expires = math.min(s.until, math.min(now, p.captured) + 600)
                val fresh = s.copy(fix = Some(Fix(p.latitude, p.longitude, p.accuracy,
                  Instant.ofEpochSecond(p.captured), Instant.ofEpochSecond(expires))))
                if action == "refresh" || action == "update" then ZIO.succeed(save(fresh))
                else replace(fresh)
          case _ => ZIO.succeed(Response.status(Status.BadRequest))

  def start(host: HostConfig): ZIO[Scope, Nothing, Routes[Any, Response]] =
    def now = Clock.instant.map(_.getEpochSecond)
    val bus = host.publicUrl("bus")
    val root = host.publicUrl("")
    val secure = !host.isLocal
    val forbidden = Response.status(Status.Forbidden)
    // Bus is a public site. Only these two operations support its exact origin. Neither
    // returns coordinates or allows Bus to enable sharing on a user's behalf.
    def deviceRequest(r: Request)(run: (String, String, Long) => Task[Response]): Task[Response] =
      val origin = r.headers.get("Origin")
      val permitted = origin.contains(bus) || origin.contains(root) ||
        (r.method == Method.GET && origin.isEmpty && r.headers.get("Sec-Fetch-Site").contains("same-origin"))
      def cors(response: Response) =
        if origin.contains(bus) then response.addHeader("Access-Control-Allow-Origin", bus)
          .addHeader("Access-Control-Allow-Credentials", "true").addHeader("Vary", "Origin")
        else response
      (SignedInUser.email(r), Web.cookieValue(r, DeviceCookie)) match
        case (Some(owner), Some(device)) if permitted =>
          identities.locationDevice(owner).flatMap { saved =>
            if saved.contains(Signer.pkceChallenge(device)) then now.flatMap(run(owner, device, _))
            else ZIO.succeed(forbidden)
          }.map(cors)
        case _ => ZIO.succeed(cors(forbidden))

    for
      lock <- Semaphore.make(1)
      _ <- (ZIO.sleep(30.seconds) *> lock.withPermit(now.map(sweep))).forever.forkScoped
    yield
      def guarded(effect: Task[Response]) =
        lock.withPermit(effect).catchAll(_ => ZIO.succeed(Response.status(Status.ServiceUnavailable)))
      Routes(
        Method.GET / "auth" / "location" -> handler((r: Request) => SignedInUser.email(r) match
          case None => ZIO.succeed(Response.status(Status.Unauthorized))
          case Some(owner) => guarded(for
            saved <- identities.locationDevice(owner)
            here = saved.exists(hash => Web.cookieValue(r, DeviceCookie).exists(d => Signer.pkceChallenge(d) == hash))
            t <- now
          yield page(owner, open(owner, t), host, here, saved.nonEmpty))),
        Method.GET / "api" / "location" / "device" -> handler((r: Request) => guarded(deviceRequest(r) { (owner, device, t) =>
          val slot = open(owner, t)
          // A returning settings tab can outlive its in-memory slot. Renew its clear key as well.
          val controls = Option.unless(r.headers.get("Origin").contains(bus))("clearKey" -> slot.clearKey)
          ZIO.succeed(Web.json((Map("version" -> slot.version) ++ controls).toJson).addCookie(deviceCookie(device, secure)))
        })),
        Method.POST / "api" / "location" / string("action") -> handler((action: String, r: Request) =>
          r.body.asString.orElseSucceed("").flatMap { body =>
            val point = body.fromJson[Point].toOption
            if action == "refresh" then guarded(deviceRequest(r) { (owner, _, t) =>
              change(owner, point.flatMap(_.version).getOrElse(""), action, point, t, secure)
            })
            else (SignedInUser.email(r), r.headers.get("X-Location-Version")) match
              case (Some(owner), Some(version)) if r.headers.get("Origin").contains(root) &&
                  (action != "always" || r.headers.get("X-Confirm-Continuous").contains("yes")) =>
                guarded(now.flatMap(t => change(owner, version, action, point, t, secure)))
              case _ => ZIO.succeed(forbidden)
          }),
      )

private[auth] object LocationSharing:
  private val DeviceCookie = "bs_location_device"
  private def deviceCookie(value: String, secure: Boolean) = Web.cookie(DeviceCookie, value, 365.days, secure)

  final case class Point(latitude: Double, longitude: Double, accuracy: Double, captured: Long, version: Option[String] = None) derives JsonDecoder:
    def valid(now: Long): Boolean =
      math.abs(latitude) <= 90 && math.abs(longitude) <= 180 && accuracy.isFinite && accuracy >= 0 &&
        captured >= now - 60 && captured <= now + 5

  final case class Fix(latitude: Double, longitude: Double, accuracyMeters: Double, capturedAt: Instant, expiresAt: Instant) derives JsonEncoder
  final case class Slot(version: String, until: Long, periodic: Boolean = false, fix: Option[Fix] = None,
    clearKey: String = Signer.randomNonce())
  final case class Receipt(version: String, until: Long, periodic: Boolean, expiresAt: Option[Instant]) derives JsonEncoder

  private lazy val script = scala.util.Using.resource(
    scala.io.Source.fromResource("location-sharing.js"))(_.mkString)

  private def page(owner: String, slot: Slot, host: HostConfig, here: Boolean, enabled: Boolean): Response =
    Web.page("Location sharing",
      s"""<p>Signed in as <strong>${Web.escape(owner)}</strong></p>
         |<a class="button" href="${AuthCore.LogoutPath}?next=location">Sign out</a>
         |<p class="muted">Use the same account as your agent. Signing out pauses updates here.
         |To remove the latest location and disable sharing, choose “Stop and clear location” first.</p>
         |<p>Share your precise location with your authorized agents. Only the latest fix is kept
         |in server memory. It expires after 10 minutes or when the session ends.</p>
         |<p class="notice" role="status" id="status" data-version="${slot.version}" data-clear="${slot.clearKey}"
         | data-here="${here}" data-enabled="${enabled}"
         | data-expires="${slot.fix.fold("")(_.expiresAt.toString)}" data-until="${slot.until}"></p>
         |<p id="reload" hidden><a href="/auth/location">Reload sharing controls</a></p>
         |<form id="controls">
         |<button type="button" id="once">Share once</button>
         |<button type="button" id="start">Share for 1 hour</button>
         |<button type="button" id="always">Share until I turn it off</button>
         |<button type="button" id="clear">Stop and clear location</button>
         |</form>
         |<p class="muted">One-hour sharing updates every two minutes while this page stays open and visible.
         |Ongoing sharing resumes in this browser when you open CB Buses or this page while signed in.
         |Updates pause when hidden or locked. Choosing a new mode replaces the previous one across devices.</p>
         |<p class="muted">Choose “Read my latest precise location” when connecting your agent to Billding Software.
         |Agents may keep information they already received.</p>
         |<a class="button" href="${Web.escape(host.publicUrl("bus"))}/">CB Buses</a>
         |<a class="button" href="/">All apps</a>
         |<script>$script</script>""".stripMargin)
      .addHeader("Referrer-Policy", "no-referrer")
      .addHeader("Permissions-Policy", "geolocation=(self)")
