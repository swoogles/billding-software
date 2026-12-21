package com.billding.trmnl

import com.billding.cbbus.CbBusTools
import com.billding.dance.{Butte, Kind}
import com.billding.feasts.FeastsApp
import com.billding.list.Groceries
import com.billding.sayings.SayingsApp
import com.billding.school.SchoolApp
import zio.*

import java.time.format.DateTimeFormatter
import java.time.temporal.ChronoUnit
import java.time.{LocalDate, OffsetDateTime, ZoneId, ZonedDateTime}
import java.util.Locale

/** Which screen a wake gets: a pin first, else the next screen in the rotation allowed now. */
object Rotation:
  /** The screen, the rotation's new place, and the settings to save if the pin was used up. */
  def pick(config: Lineup, now: ZonedDateTime, last: Int): (Screen, Int, Option[Lineup]) =
    val pinNow = config.pin.filter(_.until.forall(u => java.time.Instant.parse(u).isAfter(now.toInstant)))
    val expired = config.pin.isDefined && pinNow.isEmpty
    pinNow.flatMap(p => Screen.find(p.screen).map(p -> _)) match
      case Some((p, screen)) => (screen, last, Option.when(p.once)(config.copy(pin = None)))
      case None =>
        val eligible = config.playlist
          .filter(_.allows(now.getHour, now.getDayOfWeek.getValue))
          .filter(s => s.screen != Screen.Message.id || config.message.isDefined)
          .flatMap(s => Screen.find(s.screen))
        val cleared = Option.when(expired)(config.copy(pin = None))
        if eligible.isEmpty then (Screen.Glance, last, cleared)
        else
          val next = Math.floorMod(last + 1, eligible.size)
          (eligible(next), next, cleared)

/** A double-press of the display's button (it sends the action's name, or "true" on older
  * firmware, in a `special_function` header). Returns the settings to use (and save, if changed)
  * and the rotation place to pick the next screen from.
  */
object Button:
  def press(action: String, config: Lineup, last: Int, showing: Option[String]): (Lineup, Int) =
    action match
      case "rewind"           => (config, last - 2) // the pick steps forward one, so this lands one back
      case "restart_playlist" => (config.copy(pin = None), -1)
      case "toggle_hold" =>
        if config.pin.isDefined then (config.copy(pin = None), last)
        else showing.flatMap(Screen.find) match
          case Some(screen) => (config.copy(pin = Some(Pin(screen.id))), last)
          case None         => (config, last)
      case _ => (config, last)

  /** The action a press means: the one the device named if we carry it out, else the household's. */
  def action(header: String, config: Lineup): String =
    if Lineup.ButtonChoices.exists(_._1 == header) then header else config.button

/** Gathers each screen's content from the other apps in the host (in-process, read only) and draws
  * it. Every source has a short wait and falls back to "not reachable": a display must never get
  * an error instead of a picture.
  */
final class Screens(store: TrmnlStore, publicUrl: String):
  private val Zone = ZoneId.of("America/Denver")
  private val Patience = 3.seconds
  private val funTurn = java.util.concurrent.atomic.AtomicInteger(0)
  private val feed = AgendaCache()
  /** The last feed read into events, so a wake doesn't expand every repeating event again. */
  private val read = Unsafe.unsafe(implicit u => Ref.unsafe.make(Option.empty[(String, LocalDate, List[Agenda.Event])]))

  private def now: UIO[ZonedDateTime] = Clock.instant.map(_.atZone(Zone))

  private def dateLine(t: ZonedDateTime) = t.format(DateTimeFormatter.ofPattern("EEEE, MMMM d", Locale.US))

  private[trmnl] def clock(minuteOfDay: Int): String =
    val h = (minuteOfDay / 60) % 24
    f"${if h % 12 == 0 then 12 else h % 12}:${minuteOfDay % 60}%02d ${if h < 12 then "AM" else "PM"}"

  private def quietly[A](stage: String)(effect: Task[Option[A]]): UIO[Option[A]] =
    effect.timeout(Patience).map(_.flatten)
      .tapError(e => ZIO.logWarning(s"TRMNL couldn't read $stage: ${e.getMessage}") @@ ZIOAspect.annotated("stage", s"trmnl-source-$stage"))
      .orElseSucceed(None)

  /** Today's lunch until 1 PM, then the next school day's. */
  def lunch(t: ZonedDateTime): UIO[Option[Content.Lunch]] =
    quietly("lunch") {
      SchoolApp.menus.get(Patience).flatMap(_.fold(ZIO.none) { menus =>
        val from = if t.getHour >= 13 then t.toLocalDate.plusDays(1) else t.toLocalDate
        menus.lunch(from).map(_._1.headOption.map { d =>
          val date = LocalDate.parse(d.date)
          val day =
            if date == t.toLocalDate then "Today"
            else if date == t.toLocalDate.plusDays(1) then "Tomorrow"
            else date.getDayOfWeek.getDisplayName(java.time.format.TextStyle.FULL, Locale.US)
          Content.Lunch(day, d.items, d.noSchool, d.note)
        })
      })
    }

  /** The next buses from the household's stop to each destination it picked (one or both ways). */
  def bus(config: Lineup, t: ZonedDateTime): List[Content.Bus] =
    (config.busTo :: List(config.busAlsoTo).filter(_.nonEmpty)).distinct.flatMap { to =>
      CbBusTools.upcoming(config.busFrom, to, t, 6).toOption
        .map(u => Content.Bus(Content.Bus.short(u.from), Content.Bus.short(u.to), u.trips.map(tr => clock(tr.departs) -> tr.inMinutes)))
    }

  def dance(t: ZonedDateTime): Content.Dance =
    val ahead = Butte.events.filter(e => OffsetDateTime.parse(e.start).toInstant.isAfter(t.toInstant)).sortBy(e => OffsetDateTime.parse(e.start).toInstant)
    val next = ahead.headOption.map { e =>
      val start = OffsetDateTime.parse(e.start).atZoneSameInstant(Zone)
      val when = if e.allDay then start.format(DateTimeFormatter.ofPattern("EEE MMM d", Locale.US))
                 else start.format(DateTimeFormatter.ofPattern("EEE MMM d, h:mm a", Locale.US))
      (e.title, when, e.place.name)
    }
    val show = ahead.find(_.kind == Kind.Show).map { e =>
      e.title -> ChronoUnit.DAYS.between(t.toLocalDate, OffsetDateTime.parse(e.start).atZoneSameInstant(Zone).toLocalDate)
    }
    Content.Dance(next, show)

  def groceries: UIO[Option[Content.Groceries]] =
    quietly("groceries") {
      Groceries.running(Patience).flatMap(_.fold(ZIO.none)(_.toBuy.map(sections =>
        Some(Content.Groceries(sections.map((s, items) => s -> items.map((n, amt) => if amt.isEmpty then n else s"$n ($amt)"))))
      )))
    }

  /** Forgets the cached feed (a new calendar was connected, or it was removed). */
  def calendarChanged: UIO[Unit] = feed.clear *> read.set(None)

  /** The week ahead from the family calendar, or None when none is connected (or it can't be read). */
  def calendar(t: ZonedDateTime): UIO[Option[Content.Calendar]] =
    store.calendarUrl.orElseSucceed(None).flatMap {
      case None => ZIO.none
      case Some(url) =>
        quietly("calendar") {
          for
            text   <- feed.text(url)
            day     = t.toLocalDate
            have   <- read.get
            events <- have match
              case Some((body, d, evs)) if (body eq text) && d == day => ZIO.succeed(evs)
              case _ =>
                ZIO.attemptBlocking(Agenda.events(text, day.atStartOfDay(Zone), day.plusDays(8).atStartOfDay(Zone)))
                  .flatMap(ZIO.fromEither(_).mapError(RuntimeException(_)))
                  .tap(evs => read.set(Some((text, day, evs))))
          yield Some(Agenda.days(events, t))
        }
    }

  /** A saying and a recipe take turns; if one has nothing, the other shows. */
  def fun: UIO[Content.Fun] =
    val saying = quietly("saying")(SayingsApp.founding.get(Patience).flatMap(_.fold(ZIO.none)(identity)).map(_.map { e =>
      Content.Fun.Saying(e.text, e.authorName.takeWhile(_ != ' '), e.createdAt.atZone(Zone).format(DateTimeFormatter.ofPattern("MMMM yyyy", Locale.US)))
    }))
    val recipe = quietly("recipe")(FeastsApp.recipes.get(Patience).flatMap(_.fold(ZIO.none)(_.all.flatMap(all =>
      Random.shuffle(all).map(_.headOption.map(r => Content.Fun.Recipe(r.title, r.ingredients.map(i =>
        (i.amount.map(a => if a == a.floor then a.toLong.toString else a.toString).toList ++ i.unit.toList :+ i.name).mkString(" ")
      ))))
    ))))
    val order = if funTurn.getAndIncrement() % 2 == 0 then List(saying, recipe) else List(recipe, saying)
    ZIO.collectFirst(order)(identity).map(_.getOrElse(Content.Fun.Nothing))

  /** The screen as a PNG, drawn with the household's settings now. */
  /** The screen as a PNG for a display of `size` (800x480 when it didn't say). Gathering waits on
    * the other apps; drawing happens in one go afterwards, on a blocking thread.
    */
  def render(screen: Screen, config: Lineup, size: Option[(Int, Int)] = None): UIO[Array[Byte]] =
    now.flatMap { t =>
      val date = dateLine(t)
      val drawn: UIO[() => java.awt.image.BufferedImage] = screen match
        case Screen.Glance =>
          (lunch(t) <&> groceries <&> calendar(t)).map((l, g, cal) => () => Draw.glance(Content.Glance(date, l, bus(config, t), dance(t), g, cal)))
        case Screen.Groceries => groceries.map(gr => () => Draw.groceries(gr, date))
        case Screen.Bus       => ZIO.succeed(() => Draw.bus(bus(config, t), date))
        case Screen.Fun       => fun.map(f => () => Draw.fun(f, date))
        case Screen.Message =>
          store.messagePhoto.orElseSucceed(None).map(p => () => Draw.message(config.message.fold("")(_.text), p, date))
      drawn.flatMap(picture => ZIO.attemptBlocking(Draw.png(Draw.sized(size)(picture()))).orDie)
    }

  def claim(code: String, size: Option[(Int, Int)] = None): UIO[Array[Byte]] =
    ZIO.attemptBlocking(Draw.png(Draw.sized(size)(Draw.claim(code, publicUrl.stripPrefix("https://").stripPrefix("http://"))))).orDie
