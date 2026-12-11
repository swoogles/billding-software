package com.billding.dance

import com.billding.platform.client.{AppBar, Button, Http, Notice, Pwa, Text}
import com.raquo.laminar.api.L.{*, given}
import com.raquo.laminar.codecs.{BooleanAsAttrPresenceCodec, StringAsIsCodec}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.Try

/** Move the Butte: the countdown, then everything for the pieces you've picked — what's next,
  * rehearsals left, the schedule, videos, to-dos and links. The schedule is Butte (shared code);
  * only your picks are saved, to the server and on the device.
  */
object Main:

  def main(args: Array[String]): Unit =
    Pwa.Offline.register()
    val root = Option(dom.document.getElementById("app")).getOrElse(dom.document.body)
    render(root, Page.view)

  // ------------------------------------------------------------------------------------------
  // Time, in Mountain time whatever the phone's zone
  // ------------------------------------------------------------------------------------------

  object When:
    private val Zone = "America/Denver"
    private val Hour = 3600 * 1000.0

    def ms(iso: String): Double = new js.Date(iso).getTime()

    private def format(at: Double, opts: js.Dynamic): String =
      opts.updateDynamic("timeZone")(Zone)
      new js.Date(at).asInstanceOf[js.Dynamic].toLocaleString("en-US", opts).asInstanceOf[String]

    /** "2026-12-11": the day it is in Mountain time. */
    def dayKey(at: Double): String =
      new js.Date(at).asInstanceOf[js.Dynamic].toLocaleDateString("en-CA", js.Dynamic.literal(timeZone = Zone)).asInstanceOf[String]

    def daysFrom(now: Double, at: Double): Int =
      def utc(key: String) = js.Date.parse(key + "T00:00:00Z")
      math.round((utc(dayKey(at)) - utc(dayKey(now))) / (24 * Hour)).toInt

    def day(at: Double): String  = format(at, js.Dynamic.literal(weekday = "short", month = "short", day = "numeric"))
    def month(at: Double): String = format(at, js.Dynamic.literal(month = "long", year = "numeric"))
    def time(at: Double): String = format(at, js.Dynamic.literal(hour = "numeric", minute = "2-digit")).replace(":00", "")

    /** "Today", "Tomorrow", or "Sun, Dec 13". */
    def relative(now: Double, at: Double): String = daysFrom(now, at) match
      case 0 => "Today"
      case 1 => "Tomorrow"
      case _ => day(at)

    def hours(e: Event): String =
      if e.allDay then "Time to be announced"
      else if e.kind == Kind.Show then s"Call ${time(ms(e.start))}"
      else
        val (from, to) = (time(ms(e.start)), time(ms(e.end)))
        // "5:30–6:45 PM", or "11 AM–1 PM" across noon.
        if from.takeRight(2) == to.takeRight(2) then s"${from.dropRight(3)}–$to" else s"$from–$to"

    def long(key: String): String = day(ms(key + "T12:00:00-07:00")) + ", " + key.take(4)

  import When.*

  // ------------------------------------------------------------------------------------------
  // The page
  // ------------------------------------------------------------------------------------------

  object Page:
    private val CacheKey = "dance.prefs"
    private val notice   = Notice()
    private val now      = Var(js.Date.now())
    private val prefs    = Var(Option.empty[Prefs])
    private val showPast = Var(false)
    private val newTodo  = Var("")

    private def cached: Option[Prefs] =
      Try(Option(dom.window.localStorage.getItem(CacheKey)).flatMap(_.fromJson[Prefs].toOption)).toOption.flatten

    private def load(): Unit =
      cached.foreach(p => prefs.set(Some(p)))
      Http.get[Prefs]("/api/me").foreach {
        case Right(p) => prefs.set(Some(p)); keep(p)
        case Left(err) => if prefs.now().isEmpty then prefs.set(Some(Prefs())); notice.fail(s"Couldn't load your picks: $err")
      }

    private def keep(p: Prefs): Unit = Try(dom.window.localStorage.setItem(CacheKey, p.toJson))

    private def change(f: Prefs => Prefs): Unit =
      val next = f(prefs.now().getOrElse(Prefs())).copy(chosen = true)
      prefs.set(Some(next)); keep(next)
      Http.put[Prefs]("/api/me", next.toJson).foreach {
        case Right(_)  => notice.clear()
        case Left(err) => notice.fail(s"Not saved: $err (it's kept on this device)")
      }

    private val chosen: Signal[Set[String]] = prefs.signal.map(_.map(_.pieces).getOrElse(Set.empty)).distinct

    def view: HtmlElement =
      load()
      div(
        AppBar("Move the Butte"),
        onMountUnmountCallbackWithState(
          _ => dom.window.setInterval(() => now.set(js.Date.now()), 30 * 1000),
          (_, handle) => handle.foreach(dom.window.clearInterval),
        ),
        mainTag(
          cls := "butte",
          child <-- now.signal.map(countdown),
          notice.view,
          child <-- prefs.signal.map {
            case None    => Text.muted("Loading…")
            case Some(_) => emptyNode
          },
          chooser,
          child <-- now.signal.combineWith(chosen).map((t, c) => pieceCards(t, c)),
          child <-- now.signal.combineWith(chosen).map((t, c) => nextUp(t, c)),
          schedule,
          child <-- chosen.map(videos),
          todos,
          links,
          Text.muted(cls := "footer",
            s"Updated ${long(Butte.updated)}. News lands in the WhatsApp group first; this page is the tidy version."),
        ),
      )

    // --- the countdown ---------------------------------------------------------------------

    private def countdown(t: Double): HtmlElement =
      Butte.events.find(e => e.kind == Kind.Show && ms(e.end) > t) match
        case None =>
          div(cls := "hero", div(cls := "big", "That's a wrap"), div(cls := "sub", "Thanks for dancing."))
        case Some(show) =>
          val n = daysFrom(t, ms(show.start))
          val big = n match
            case 0 => "Tonight"
            case 1 => "Tomorrow"
            case _ => s"$n days"
          val what = if show.id == Butte.opening.id then "until opening night" else s"until the ${show.title.toLowerCase}"
          div(cls := "hero",
            div(cls := "big", big),
            div(cls := "label", if n <= 1 then show.title else what),
            div(cls := "sub", s"${day(ms(show.start))} · call ${time(ms(show.start))} · ${show.place.name}"),
          )

    // --- which pieces you're in ------------------------------------------------------------

    private def chooser: HtmlElement =
      div(cls := "chooser",
        child <-- prefs.signal.map(p =>
          if p.exists(!_.chosen) then h2(cls := "ask", "Which pieces are you in?") else h2("Your pieces")),
        div(cls := "picks",
          Butte.pieces.map { piece =>
            label(cls := "pick",
              cls <-- chosen.map(c => if c(piece.id) then "on" else ""),
              input(typ := "checkbox",
                checked <-- chosen.map(_(piece.id)),
                onClick.mapToChecked --> (on => change(p => p.copy(pieces = if on then p.pieces + piece.id else p.pieces - piece.id)))),
              span(cls := "pick-name", piece.name),
              span(cls := "pick-when", if piece.style == piece.name then piece.when else s"${piece.style} · ${piece.when}"),
            )
          },
        ),
      )

    // --- rehearsals left, per piece --------------------------------------------------------

    private def pieceCards(t: Double, c: Set[String]): HtmlElement =
      val milestone = Butte.events.find(e => e.kind != Kind.Rehearsal && ms(e.start) > t)
      div(cls := "pieces",
        Butte.pieces.filter(p => c(p.id)).map { piece =>
          val left = Butte.events.filter(e => e.kind == Kind.Rehearsal && e.pieces(piece.id) && ms(e.end) > t)
          val before = milestone.map(m => left.count(e => ms(e.start) < ms(m.start)))
          div(cls := "card piece",
            div(cls := "count", left.size.toString),
            div(
              strong(s"${piece.name}: rehearsal${if left.size == 1 then "" else "s"} left"),
              (before, milestone) match
                case (Some(b), Some(m)) if left.nonEmpty =>
                  Text.muted(s"$b before the ${m.title.toLowerCase} (${day(ms(m.start))})")
                case _ => emptyNode,
              Text.muted(s"${piece.when} · ${Butte.Gunnison.name}"),
            ),
          )
        },
      )

    // --- what's next -----------------------------------------------------------------------

    private def nextUp(t: Double, c: Set[String]): Node =
      Butte.events.find(e => e.involves(c) && ms(e.end) > t) match
        case None => emptyNode
        case Some(e) =>
          val on = ms(e.start) <= t
          div(cls := "card next",
            div(cls := "eyebrow", if on then "Happening now" else s"Next up · ${relative(t, ms(e.start))}"),
            h3(e.title),
            p(s"${day(ms(e.start))} · ${hours(e)}"),
            a(href := e.place.mapUrl, target := "_blank", rel := "noopener", s"${e.place.name}, ${e.place.town}"),
            Option.when(e.note.nonEmpty)(Text.muted(e.note)),
          )

    // --- the schedule ----------------------------------------------------------------------

    private def schedule: HtmlElement =
      div(
        h2("Schedule"),
        child <-- now.signal.combineWith(chosen, showPast.signal).map { (t, c, past) =>
          val mine = Butte.events.filter(_.involves(c))
          val (done, coming) = mine.partition(e => ms(e.end) <= t)
          val shown = if past then mine else coming
          div(
            if c.isEmpty then Text.hint("Pick your pieces above to add their rehearsals.") else emptyNode,
            shown.groupBy(e => month(ms(e.start))).toList.sortBy((_, es) => es.head.start).map { (m, es) =>
              div(cls := "month",
                h3(m),
                ul(cls := "events", es.map(e => eventRow(t, e, ms(e.end) <= t))),
              )
            },
            if done.nonEmpty then
              Button.quiet(if past then "Hide past dates" else s"Show ${done.size} past date${if done.size == 1 then "" else "s"}",
                onClick --> (_ => showPast.update(!_)))
            else emptyNode,
          )
        },
      )

    private def eventRow(t: Double, e: Event, past: Boolean): HtmlElement =
      li(cls := s"event ${e.kind.toString.toLowerCase}", cls := (if past then "past" else ""),
        div(cls := "when",
          div(cls := "date", relative(t, ms(e.start))),
          div(cls := "time", hours(e)),
        ),
        div(cls := "what",
          strong(e.title),
          if e.mandatory then span(cls := "pill must", "Mandatory") else emptyNode,
          e.pieces.toList.flatMap(Butte.piece).map(p => span(cls := s"pill piece-${p.id}", p.name)),
          div(a(href := e.place.mapUrl, target := "_blank", rel := "noopener", cls := "place", e.place.name)),
          Option.when(e.note.nonEmpty)(div(cls := "detail", e.note)),
        ),
      )

    // --- videos ----------------------------------------------------------------------------

    private val allow           = htmlAttr("allow", StringAsIsCodec)
    private val allowFullscreen = htmlAttr("allowfullscreen", BooleanAsAttrPresenceCodec)

    private def videos(c: Set[String]): HtmlElement =
      val vs = Butte.videos.filter(v => c(v.piece))
      div(
        h2("Videos"),
        if vs.isEmpty then Text.muted("No videos yet. The leaders' teaching videos will show up here for the pieces you pick.")
        else div(cls := "videos", vs.map(video)),
      )

    /** A thumbnail until tapped, so the page doesn't load every player at once. */
    private def video(v: Video): HtmlElement =
      val playing = Var(false)
      div(cls := "video",
        child <-- playing.signal.map {
          case false =>
            button(typ := "button", cls := "thumb", aria.label := s"Play ${v.title}",
              img(src := s"https://i.ytimg.com/vi/${v.youtube}/hqdefault.jpg", alt := ""),
              span(cls := "play", "▶"),
              onClick --> (_ => playing.set(true)))
          case true =>
            iframe(
              src := s"https://www.youtube-nocookie.com/embed/${v.youtube}?autoplay=1&start=${v.startSeconds}",
              title := v.title,
              allow := "autoplay; encrypted-media; picture-in-picture; fullscreen",
              allowFullscreen := true,
            )
        },
        strong(v.title),
        Butte.piece(v.piece).map(p => span(cls := s"pill piece-${p.id}", p.name)),
        Option.when(v.note.nonEmpty)(Text.muted(v.note)),
      )

    // --- to-dos ----------------------------------------------------------------------------

    private def todos: HtmlElement =
      def add(): Unit =
        val text = newTodo.now().trim
        if text.nonEmpty then
          val id = s"${js.Date.now().toLong}-${(math.random() * 1e6).toInt}"
          change(p => p.copy(own = p.own :+ OwnTodo(id, text.take(Prefs.MaxText))))
          newTodo.set("")
      div(
        h2("To buy, bring or do"),
        children <-- prefs.signal.combineWith(chosen).map { (p, c) =>
          val done   = p.map(_.done).getOrElse(Set.empty)
          val shared = Butte.todos.filter(_.piece.forall(c)).map { t =>
            todoRow(t.text, done(t.id), t.piece.flatMap(Butte.piece).map(_.name),
              on => change(p => p.copy(done = if on then p.done + t.id else p.done - t.id)), None)
          }
          val own = p.map(_.own).getOrElse(Nil).map { t =>
            todoRow(t.text, t.done, None,
              on => change(p => p.copy(own = p.own.map(o => if o.id == t.id then o.copy(done = on) else o))),
              Some(() => change(p => p.copy(own = p.own.filterNot(_.id == t.id)))))
          }
          shared ++ own
        },
        form(cls := "add-todo",
          onSubmit.preventDefault --> (_ => add()),
          input(typ := "text", placeholder := "Add your own (e.g. buy knee pads)", maxLength := Prefs.MaxText,
            controlled(value <-- newTodo.signal, onInput.mapToValue --> newTodo.writer)),
          button(typ := "submit", cls := "button", "Add"),
        ),
      )

    private def todoRow(text: String, done: Boolean, piece: Option[String], toggle: Boolean => Unit, remove: Option[() => Unit]): HtmlElement =
      div(cls := "todo", cls := (if done then "done" else ""),
        label(
          input(typ := "checkbox", checked := done, onClick.mapToChecked --> toggle),
          span(text),
          piece.map(n => span(cls := "pill", n)),
        ),
        remove.map(r => button(typ := "button", cls := "text-button remove", aria.label := s"Remove $text", "×", onClick --> (_ => r()))),
      )

    // --- links -----------------------------------------------------------------------------

    private def links: HtmlElement =
      div(
        h2("Links"),
        ul(cls := "links",
          children <-- chosen.map(c => Butte.links.filter(_.piece.forall(c)).map { l =>
            li(a(href := l.url, target := "_blank", rel := "noopener", l.title),
              Option.when(l.note.nonEmpty)(span(cls := "muted", s" — ${l.note}")))
          }),
        ),
      )
