package com.billding.trmnl

import com.billding.cbbus.CbBusTools
import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp}
import com.billding.platform.hosting.Requests.*
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*
import zio.json.*

import java.io.ByteArrayInputStream
import java.time.{Duration as JDuration, ZoneId}
import java.util.Base64
import javax.imageio.ImageIO
import javax.sql.DataSource

/** TRMNL, at trmnl.<domain>: our own server for the TRMNL e-ink display ("bring your own server").
  * The display calls /api/setup once and /api/display on every wake, and gets a picture drawn here
  * from the family's other apps (School, cb-bus, Move the Butte, List, Sayings, Feasts). The page
  * is where the family picks what it shows and when, shows something now, or sends a message.
  */
object TrmnlApp extends HostedApp:
  val name      = "trmnl"
  val subdomain = "trmnl"
  override val title       = "TRMNL"
  override val description = "The e-ink display by the door: what it shows, and when"
  val access    = Access.Members(Set("family"))

  // The display has no cookie of ours: it uses the key /api/setup gave it, and image links carry
  // an unguessable id. An unclaimed display only ever gets its claim screen.
  override val publicPaths = Set("/api/setup", "/api/display", "/api/log", "/api/image")

  override val agentReads = List(
    AppRead.field("get_settings", "What the TRMNL display shows: its rotation, refresh time, bus stops, pinned screen and message.", "/api/state", "config"),
  )

  val web = WebApp(
    folder          = "trmnl",
    name            = "TRMNL",
    shortName       = "TRMNL",
    description     = "The e-ink display by the door: what it shows, and when",
    themeColor      = "#3a3a3a",
    backgroundColor = "#3a3a3a",
  )

  val Schema = "trmnl"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    context.database(Schema).flatMap(build(_, context.publicUrl))

  def build(pool: DataSource, publicUrl: String): Task[Routes[Any, Response]] =
    for
      images <- Ref.make(Map.empty[String, (Array[Byte], Long)])
      turns  <- Ref.make(Map.empty[String, Int])
    yield Api(TrmnlStore(pool), publicUrl, images, turns).routes

final class Api(store: TrmnlStore, publicUrl: String, images: Ref[Map[String, (Array[Byte], Long)]], turns: Ref[Map[String, Int]]):
  import TrmnlApp.web

  private val screens = Screens(store, publicUrl)
  private val Zone = ZoneId.of("America/Denver")
  private val KeepImages = 40
  private val MaxPhotoBody = 6_000_000

  private def png(bytes: Array[Byte]): Response =
    Response(body = Body.fromChunk(Chunk.fromArray(bytes)))
      .addHeader(Header.ContentType(MediaType.image.png))
      .addHeader(Header.CacheControl.NoStore)

  private def header(r: Request, name: String): Option[String] = r.rawHeader(name).map(_.trim).filter(_.nonEmpty)

  /** Keeps a drawn picture for the display to fetch, and gives back its link and a file name that
    * only changes when the picture does (the display skips a redraw when it's the same).
    */
  private def offer(bytes: Array[Byte]): UIO[(String, String)] =
    for
      id <- ZIO.succeed(TrmnlStore.code(24))
      at <- Clock.currentTime(java.util.concurrent.TimeUnit.MILLISECONDS)
      _  <- images.update(m => (m + (id -> (bytes, at))).toList.sortBy(-_._2._2).take(KeepImages).toMap)
      digest = java.security.MessageDigest.getInstance("SHA-256").digest(bytes).take(8).map("%02x".format(_)).mkString
    yield (s"$publicUrl/api/image?id=$id", digest)

  // ---- The display ------------------------------------------------------------------------

  /** First contact after Wi-Fi setup: a key, the claim code, and the claim screen. */
  private def setup(r: Request): Task[Response] =
    header(r, "ID") match
      case None => ZIO.succeed(Response.json(Map("status" -> "404", "message" -> "No device ID was sent.").toJson).status(Status.NotFound))
      case Some(mac) =>
        for
          d        <- store.setup(mac.toUpperCase(java.util.Locale.ROOT), header(r, "Model").getOrElse(""), header(r, "FW-Version").getOrElse(""))
          picture  <- screens.claim(d.friendlyId, Report.size(header(r, "Width"), header(r, "Height")))
          (url, _) <- offer(picture)
          _        <- ZIO.logInfo(s"TRMNL ${d.friendlyId} set up (${d.model} ${d.firmware})") @@ ZIOAspect.annotated("stage", "trmnl-setup")
        yield Response.json(SetupReply(200, d.apiKey, d.friendlyId, url, s"Claim it at ${publicUrl.stripPrefix("https://")} with code ${d.friendlyId}").toJson)

  /** Every wake: the picture to show and when to wake next. */
  private def display(r: Request): Task[Response] =
    header(r, "Access-Token") match
      case None => ZIO.succeed(Response.json(DisplayReply(500, "", "", 300, error = Some("No access token was sent.")).toJson).status(Status.Unauthorized))
      case Some(key) =>
        store.byKey(key).flatMap {
          case None =>
            // Unknown key (forgotten on the page): set up again for a new one.
            ZIO.succeed(Response.json(DisplayReply(500, "", "", 300, resetFirmware = true, error = Some("Unknown device; set it up again.")).toJson))
          case Some(d) =>
            val report = Report.from(header(r, _))
            val pressed = header(r, "special_function")
            for
              config0 <- store.config
              t       <- Clock.instant.map(_.atZone(Zone))
              last0   <- turns.get.map(_.getOrElse(d.mac, -1))
              action   = pressed.filter(_ => d.claimedBy.isDefined).map(Button.action(_, config0))
              (config, last) = action.fold((config0, last0))(Button.press(_, config0, last0, d.showing))
              chosen   = if d.claimedBy.isEmpty then None else Some(Rotation.pick(config, t, last))
              _       <- ZIO.foreachDiscard(chosen)((_, next, _) => turns.update(_ + (d.mac -> next)))
              toSave   = chosen.flatMap(_._3).orElse(Option.when(config != config0)(config))
              _       <- ZIO.foreachDiscard(toSave)(c => store.saveConfig(c, "trmnl"))
              picture <- chosen.fold(screens.claim(d.friendlyId, report.size))(c => screens.render(c._1, toSave.getOrElse(config), report.size))
              offered <- offer(picture)
              showing  = chosen.fold("claim")(_._1.id)
              _       <- store.seen(d.mac, report, showing)
              _       <- ZIO.foreachDiscard(header(r, "Reset-Reason").filter(Api.troubling))(why =>
                           ZIO.logWarning(s"TRMNL ${d.friendlyId} restarted after $why") @@ ZIOAspect.annotated("stage", "trmnl-device-reset"))
              _       <- ZIO.logInfo(s"TRMNL ${d.friendlyId} shows $showing (${picture.length} bytes${action.fold("")(a => s", button: $a")})") @@
                           ZIOAspect.annotated("stage", "trmnl-display")
            yield Response.json(DisplayReply(0, offered._1, offered._2, config.refreshMinutes * 60, special_function = config.button).toJson)
        }

  /** The display's own problem reports, kept in our logs. */
  private def deviceLog(r: Request): Task[Response] =
    for
      key  <- ZIO.succeed(header(r, "Access-Token"))
      who  <- ZIO.foreach(key)(store.byKey).map(_.flatten.fold("unknown")(_.friendlyId))
      text <- r.body.asString.orElseSucceed("")
      _    <- ZIO.logWarning(s"TRMNL $who reported: ${text.take(2000)}") @@ ZIOAspect.annotated("stage", "trmnl-device-log")
    yield Response.json("""{"status":200}""")

  private def image(r: Request): Task[Response] =
    images.get.map(m => r.url.queryParam("id").flatMap(m.get).fold(Response.status(Status.NotFound))((b, _) => png(b)))

  // ---- The page ---------------------------------------------------------------------------

  private def state: Task[Response] =
    for
      config  <- store.config
      devices <- store.devices
      cal     <- store.calendarUrl
      latest  <- FirmwareWatch.latest.timeout(1500.millis).map(_.flatten)
    yield ok(State(config, devices.map(_.view), CbBusTools.stopNames, publicUrl, cal.map(Api.calendarHint), latest))

  /** Connects a calendar, after checking that its feed can be read. */
  private def saveCalendar(r: Request): Task[Response] =
    for
      by     <- me(r)
      in     <- body[CalendarLink](r)
      url    <- ZIO.fromEither(Agenda.normalize(in.url)).catchAll(refuse(Status.BadRequest, _))
      text   <- Agenda.fetch(url).catchAll(e =>
                  ZIO.logWarning(s"TRMNL calendar check failed: ${e.getMessage}") @@ ZIOAspect.annotated("stage", "trmnl-calendar-check") *>
                    refuse(Status.BadRequest, "That calendar address didn't answer. Copy the secret iCal address again."))
      now    <- Clock.instant.map(_.atZone(Zone))
      _      <- ZIO.fromEither(Agenda.events(text, now, now.plusDays(1))).catchAll(refuse(Status.BadRequest, _))
      _      <- store.saveCalendarUrl(Some(url), by)
      _      <- screens.calendarChanged
      _      <- ZIO.logInfo(s"TRMNL calendar connected by $by") @@ ZIOAspect.annotated("stage", "trmnl-calendar")
      s      <- state
    yield s

  private def clearCalendar(r: Request): Task[Response] =
    for
      by <- me(r)
      _  <- store.saveCalendarUrl(None, by)
      _  <- screens.calendarChanged
      s  <- state
    yield s

  private def saveConfig(r: Request): Task[Response] =
    for
      by   <- me(r)
      in   <- body[Lineup](r)
      now  <- store.config
      // The page sends the rotation and choices; the pin and message are changed by their own routes.
      c    <- ZIO.fromEither(Lineup.check(in.copy(pin = now.pin, message = now.message))).catchAll(refuse(Status.BadRequest, _))
      _    <- refuse(Status.BadRequest, "Those aren't stops on the bus timetable.").when(
                (c.busTo :: List(c.busAlsoTo).filter(_.nonEmpty)).exists(to => CbBusTools.upcoming(c.busFrom, to, java.time.ZonedDateTime.now(Zone), 1).isLeft))
      _    <- store.saveConfig(c, by)
    yield ok(c)

  private def showNow(r: Request): Task[Response] =
    for
      by     <- me(r)
      in     <- body[ShowNow](r)
      screen <- ZIO.fromOption(Screen.find(in.screen)).orElse(refuse(Status.BadRequest, "That isn't one of the screens."))
      t      <- Clock.instant
      pin    <- in.mode match
                  case "once" => ZIO.succeed(Pin(screen.id, once = true))
                  case "hour" => ZIO.succeed(Pin(screen.id, until = Some(t.plus(JDuration.ofHours(1)).toString)))
                  case "pin"  => ZIO.succeed(Pin(screen.id))
                  case _      => refuse(Status.BadRequest, "Choose next wake, an hour, or until cleared.")
      c      <- store.config.map(_.copy(pin = Some(pin)))
      _      <- store.saveConfig(c, by)
    yield ok(c)

  private def clearPin(r: Request): Task[Response] =
    for
      by <- me(r)
      c  <- store.config.map(_.copy(pin = None))
      _  <- store.saveConfig(c, by)
    yield ok(c)

  /** A new message: the photo (if any) dithered for the screen now, and pinned until cleared. */
  private def sendMessage(r: Request): Task[Response] =
    for
      by    <- me(r)
      in    <- body[NewMessage](r, MaxPhotoBody)
      text   = in.text.trim
      _     <- refuse(Status.BadRequest, s"Keep the message under ${Lineup.MaxMessage} characters.").when(text.length > Lineup.MaxMessage)
      photo <- ZIO.foreach(Option(in.photo).filter(_.nonEmpty))(dataUrl)
      _     <- refuse(Status.BadRequest, "Write something or pick a photo.").when(text.isEmpty && photo.isEmpty)
      t     <- Clock.instant
      c     <- store.config.map(_.copy(
                 message = Some(Message(text, photo.isDefined, by, t.toString)),
                 pin = Some(Pin(Screen.Message.id)),
               ))
      _     <- store.saveMessage(c, photo, by)
    yield ok(c)

  private def dataUrl(raw: String): IO[Throwable, Array[Byte]] =
    raw match
      case s"data:image/$_;base64,$data" =>
        ZIO.attemptBlocking(Option(ImageIO.read(ByteArrayInputStream(Base64.getDecoder.decode(data)))))
          .orElseSucceed(None)
          .someOrElseZIO(refuse(Status.BadRequest, "That photo couldn't be read. Try a JPEG or PNG."))
          .flatMap(img => ZIO.attemptBlocking(Draw.png(Draw.dither(img))))
      case _ => refuse(Status.BadRequest, "That photo couldn't be read. Try a JPEG or PNG.")

  private def clearMessage(r: Request): Task[Response] =
    for
      by <- me(r)
      c  <- store.config.map(c => c.copy(message = None, pin = c.pin.filterNot(_.screen == Screen.Message.id)))
      _  <- store.saveMessage(c, None, by)
    yield ok(c)

  private def claim(code: String, r: Request): Task[Response] =
    for
      by <- me(r)
      ok <- store.claim(code, by)
      _  <- refuse(Status.NotFound, "No display is showing that code. Check the screen and try again.").unless(ok)
      _  <- ZIO.logInfo(s"TRMNL $code claimed") @@ ZIOAspect.annotated("stage", "trmnl-claim")
      s  <- state
    yield s

  private def forget(code: String, r: Request): Task[Response] =
    me(r) *> store.forget(code) *> state

  private def preview(id: String): Task[Response] =
    for
      screen <- ZIO.fromOption(Screen.find(id.stripSuffix(".png"))).orElse(refuse(Status.NotFound, "No such screen."))
      config <- store.config
      bytes  <- screens.render(screen, config)
    yield png(bytes)

  def routes: Routes[Any, Response] =
    Routes(
      Method.GET / ""                  -> handler(web.page),
      Method.GET / "api" / "setup"     -> handler((r: Request) => handle("trmnl-setup")(setup(r))),
      Method.GET / "api" / "display"   -> handler((r: Request) => handle("trmnl-display")(display(r))),
      Method.POST / "api" / "log"      -> handler((r: Request) => handle("trmnl-device-log")(deviceLog(r))),
      Method.GET / "api" / "image"     -> handler((r: Request) => handle("trmnl-image")(image(r))),
      Method.GET / "api" / "state"     -> handler((_: Request) => handle("trmnl-state")(state)),
      Method.PUT / "api" / "config"    -> handler((r: Request) => handle("trmnl-config")(saveConfig(r))),
      Method.POST / "api" / "show"     -> handler((r: Request) => handle("trmnl-show")(showNow(r))),
      Method.DELETE / "api" / "show"   -> handler((r: Request) => handle("trmnl-show")(clearPin(r))),
      Method.POST / "api" / "message"  -> handler((r: Request) => handle("trmnl-message")(sendMessage(r))),
      Method.DELETE / "api" / "message" -> handler((r: Request) => handle("trmnl-message")(clearMessage(r))),
      Method.PUT / "api" / "calendar"  -> handler((r: Request) => handle("trmnl-calendar")(saveCalendar(r))),
      Method.DELETE / "api" / "calendar" -> handler((r: Request) => handle("trmnl-calendar")(clearCalendar(r))),
      Method.POST / "api" / "devices" / string("code") / "claim" -> handler((code: String, r: Request) => handle("trmnl-claim")(claim(code, r))),
      Method.DELETE / "api" / "devices" / string("code") -> handler((code: String, r: Request) => handle("trmnl-forget")(forget(code, r))),
      Method.GET / "api" / "preview" / string("screen") -> handler((id: String, _: Request) => handle("trmnl-preview")(preview(id))),
    ) ++ web.routes

object Api:
  /** Restarts worth a look in the logs (a crash, a hang, a power dip), as the firmware names them. */
  def troubling(resetReason: String): Boolean =
    List("PANIC", "WDT", "BROWNOUT").exists(resetReason.toUpperCase(java.util.Locale.ROOT).contains)

  /** Which calendar is connected, without the private part of its address. */
  def calendarHint(url: String): String =
    scala.util.Try(java.net.URI(url).getHost).toOption.filter(_ != null).getOrElse("a calendar")

/** What /api/setup answers (the firmware reads these names). */
final case class SetupReply(status: Int, api_key: String, friendly_id: String, image_url: String, message: String) derives JsonEncoder

/** What /api/display answers. `refresh_rate` is seconds, and must be a number. */
final case class DisplayReply(
  status: Int,
  image_url: String,
  filename: String,
  refresh_rate: Int,
  @jsonField("reset_firmware") resetFirmware: Boolean = false,
  update_firmware: Boolean = false,
  special_function: String = "none",
  error: Option[String] = None,
) derives JsonEncoder
