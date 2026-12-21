package com.billding.trmnl

import net.fortuna.ical4j.data.CalendarBuilder
import net.fortuna.ical4j.model.{Component, Period, Property}
import net.fortuna.ical4j.model.component.VEvent
import zio.*

import java.io.StringReader
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.time.{Instant, LocalDate, LocalDateTime, OffsetDateTime, ZoneId, ZonedDateTime}
import java.time.temporal.Temporal
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Try

/** A calendar feed (Google Calendar's "secret address in iCal format", or any other iCal URL)
  * read into the events of the next few days, with repeating events expanded.
  */
object Agenda:
  final case class Event(title: String, start: ZonedDateTime, end: ZonedDateTime, allDay: Boolean)

  private def prop(e: VEvent, name: String): Option[Property] = e.getProperty[Property](name).toScala

  private def zoned(t: Temporal, zone: ZoneId): ZonedDateTime = t match
    case z: ZonedDateTime  => z.withZoneSameInstant(zone)
    case o: OffsetDateTime => o.atZoneSameInstant(zone)
    case i: Instant        => i.atZone(zone)
    case l: LocalDateTime  => l.atZone(zone)
    case d: LocalDate      => d.atStartOfDay(zone)
    case other             => ZonedDateTime.from(other).withZoneSameInstant(zone)

  /** Events overlapping [from, until), soonest first. Cancelled events and the occurrences that a
    * moved one (RECURRENCE-ID) replaces are left out.
    */
  def events(ics: String, from: ZonedDateTime, until: ZonedDateTime): Either[String, List[Event]] =
    Try {
      val zone = from.getZone
      val all = CalendarBuilder().build(StringReader(ics)).getComponents[VEvent](Component.VEVENT).asScala.toList
      val live = all.filterNot(e => prop(e, Property.STATUS).exists(_.getValue.equalsIgnoreCase("CANCELLED")))
      // Moved or cancelled single occurrences: the start they replace, per event.
      val replaced: Set[(String, Instant)] = all.flatMap { e =>
        for
          uid <- prop(e, Property.UID)
          rid <- e.getProperty[net.fortuna.ical4j.model.property.RecurrenceId[Temporal]](Property.RECURRENCE_ID).toScala
        yield uid.getValue -> zoned(rid.getDate, zone).toInstant
      }.toSet
      val window = Period[ZonedDateTime](from, until)
      live.flatMap { e =>
        val title = prop(e, Property.SUMMARY).map(_.getValue.trim).filter(_.nonEmpty).getOrElse("(busy)")
        val uid = prop(e, Property.UID).map(_.getValue).getOrElse("")
        val isOverride = prop(e, Property.RECURRENCE_ID).isDefined
        val allDay = prop(e, Property.DTSTART).exists(_.getValue.length == 8)
        Try(e.calculateRecurrenceSet[Temporal](window).asScala.toList).getOrElse(Nil).flatMap { p =>
          val start = zoned(p.getStart, zone)
          val end = zoned(p.getEnd, zone)
          Option.when(isOverride || !replaced(uid -> start.toInstant))(Event(title, start, end, allDay))
        }
      }.filter(ev => ev.end.isAfter(from) && ev.start.isBefore(until))
        .distinct
        .sortBy(ev => (ev.start.toInstant, !ev.allDay, ev.title))
    }.toEither.left.map(e => s"Couldn't read the calendar: ${e.getMessage}")

  /** Events grouped under "Today", "Tomorrow", then weekday names, for the screen. Finished events
    * are dropped; an all-day event spanning days shows on each of them.
    */
  def days(events: List[Event], now: ZonedDateTime, ahead: Int = 7): Content.Calendar =
    val today = now.toLocalDate
    def label(d: LocalDate) =
      if d == today then "Today"
      else if d == today.plusDays(1) then "Tomorrow"
      else d.format(java.time.format.DateTimeFormatter.ofPattern("EEEE, MMM d", java.util.Locale.US))
    def time(t: ZonedDateTime) =
      val h = t.getHour % 12 match { case 0 => 12; case h => h }
      val m = if t.getMinute == 0 then "" else f":${t.getMinute}%02d"
      s"$h$m${if t.getHour < 12 then "a" else "p"}"
    val live = events.filter(_.end.isAfter(now))
    val grouped = (0 until ahead).toList.map(today.plusDays(_)).map { d =>
      val on = live.filter { e =>
        if e.allDay then !e.start.toLocalDate.isAfter(d) && e.end.toLocalDate.isAfter(d)
        else e.start.toLocalDate == d || (d == today && e.start.toLocalDate.isBefore(today))
      }
      label(d) -> on.sortBy(e => (!e.allDay, e.start.toInstant)).map(e => (if e.allDay then "All day" else time(e.start)) -> e.title)
    }
    Content.Calendar(grouped.filter(_._2.nonEmpty))

  /** webcal:// links are https underneath; anything else must be https. */
  def normalize(raw: String): Either[String, String] =
    val url = raw.trim.replaceFirst("^webcal://", "https://")
    Try(URI(url)).toOption.filter(u => u.getScheme == "https" && u.getHost != null) match
      case Some(_) => Right(url)
      case None    => Left("Paste the calendar's https:// (or webcal://) iCal address.")

  private lazy val http = HttpClient.newBuilder().connectTimeout(java.time.Duration.ofSeconds(5))
    .followRedirects(HttpClient.Redirect.NORMAL).build()

  def fetch(url: String): Task[String] =
    ZIO.attemptBlockingInterrupt {
      val req = HttpRequest.newBuilder(URI(url)).timeout(java.time.Duration.ofSeconds(10)).GET().build()
      val res = http.send(req, HttpResponse.BodyHandlers.ofString())
      if res.statusCode / 100 != 2 then throw RuntimeException(s"calendar feed answered ${res.statusCode}")
      res.body
    }.timeoutFail(RuntimeException("calendar feed took over 12 seconds"))(12.seconds)

/** Keeps the last good copy of the feed for a while: displays wake often, feeds change rarely, and
  * a slow or failing feed must never hold up a picture.
  */
final class AgendaCache(ttl: Duration = 10.minutes):
  private val cached = Unsafe.unsafe(implicit u => Ref.unsafe.make(Option.empty[(String, Instant, String)]))

  /** The feed's text. A refresh runs on its own fiber, so a caller that stops waiting (a display
    * that can't wait) still leaves the fresh copy behind for the next wake.
    */
  def text(url: String): Task[String] =
    for
      now  <- Clock.instant
      have <- cached.get
      body <- have match
        case Some((u, at, body)) if u == url && at.plus(ttl).isAfter(now) => ZIO.succeed(body)
        case _ =>
          val refresh = Agenda.fetch(url).tap(b => cached.set(Some((url, now, b))))
          refresh.forkDaemon.flatMap(_.join).catchAll(e => have.collect { case (u, _, body) if u == url => body } match
            case Some(stale) => ZIO.logWarning(s"TRMNL calendar refresh failed, using the last copy: ${e.getMessage}") @@
                ZIOAspect.annotated("stage", "trmnl-calendar-fetch") as stale
            case None => ZIO.fail(e))
    yield body

  def clear: UIO[Unit] = cached.set(None)

/** The newest TRMNL firmware release, so the page can say when a display is behind. We only tell:
  * TRMNL publishes no firmware files to point a display at, and a wrong one could brick it.
  */
object FirmwareWatch:
  private val Releases = "https://api.github.com/repos/usetrmnl/trmnl-firmware/releases/latest"
  private val Ttl = 6.hours
  private val cached = Unsafe.unsafe(implicit u => Ref.unsafe.make(Option.empty[(Instant, Option[String])]))

  private def fetch: UIO[Option[String]] =
    ZIO.attemptBlockingInterrupt {
      val req = HttpRequest.newBuilder(URI(Releases)).timeout(java.time.Duration.ofSeconds(4))
        .header("Accept", "application/vnd.github+json").header("User-Agent", "billding-trmnl").GET().build()
      val res = HttpClient.newHttpClient().send(req, HttpResponse.BodyHandlers.ofString())
      if res.statusCode != 200 then throw RuntimeException(s"GitHub answered ${res.statusCode}")
      """"tag_name"\s*:\s*"([^"]+)"""".r.findFirstMatchIn(res.body).map(_.group(1).stripPrefix("v"))
    }.timeoutFail(RuntimeException("GitHub took over 5 seconds"))(5.seconds)
      .tapError(e => ZIO.logWarning(s"TRMNL couldn't check for new firmware: ${e.getMessage}") @@ ZIOAspect.annotated("stage", "trmnl-firmware-check"))
      .orElseSucceed(None)

  /** The latest version ("1.8.22"), checked at most every six hours (failures too, to stay quiet). */
  def latest: UIO[Option[String]] =
    for
      now  <- Clock.instant
      have <- cached.get
      v    <- have match
        case Some((at, v)) if at.plus(Ttl).isAfter(now) => ZIO.succeed(v)
        // On its own fiber, so a page that stops waiting still leaves the answer for next time.
        case _ => fetch.tap(v => cached.set(Some((now, v.orElse(have.flatMap(_._2)))))).forkDaemon.flatMap(_.join)
    yield v.orElse(have.flatMap(_._2))
