package com.billding.dance

import com.billding.platform.client.{Actions, AppBar, BottomTabs, Button, Card, Field, HashTabs, Http, Notice, Pwa, Settings, ShareApp, Sheet, SignIn, SignOut, Text, Undo, UserDoc}
import com.raquo.laminar.api.L.{*, given}
import com.raquo.laminar.codecs.{BooleanAsAttrPresenceCodec, StringAsIsCodec}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.util.Try

/** Move the Butte, in three tabs: Home (the countdown, what's next, to-dos, links), Practice
  * (the rehearsal music player or the videos) and Schedule. The Pieces tab is where you say which
  * pieces you dance in, and the page shows those pieces. The schedule comes from Butte (shared code).
  */
object Main:

  def main(args: Array[String]): Unit =
    // Visitors read the page signed out: a 401 means "not signed in", not "sign in now".
    Pwa.Offline.register(signInOn401 = false)
    com.billding.platform.client.Page.render(Page.view)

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

    /** Show times cover the call, not the performance. Keep the day's last show on the
      * countdown through the evening, even after its call has left Next up.
      */
    def countdownShow(now: Double): Option[Event] =
      val shows = Butte.events.filter(_.kind == Kind.Show)
      val key   = dayKey(now)
      val today = shows.filter(_.start.startsWith(key))
      today.find(e => ms(e.end) > now).orElse(today.lastOption).orElse(shows.find(e => ms(e.start) > now))

  import When.*

  // ------------------------------------------------------------------------------------------
  // The page
  // ------------------------------------------------------------------------------------------

  object Page:
    private val saved    = UserDoc("dance.prefs", Prefs())
    private val notice   = saved.notice
    private val now      = Var(js.Date.now())
    private val prefs    = saved.signal
    private val showPast = Var(false)

    private def load(): Unit =
      saved.load()
      loadVideos()
      loadTodos()

    private val chosen: Signal[Set[String]] = prefs.map(_.map(_.pieces).getOrElse(Set.empty)).distinct

    // --- which pieces the page shows -------------------------------------------------------
    // The pieces you dance in, picked on the Pieces tab. Before you've picked any, every piece.

    private def stored(key: String): Option[String] = Try(Option(dom.window.localStorage.getItem(key))).toOption.flatten

    // Left over from the old per-device "Pieces to show" filter.
    Try { dom.window.localStorage.removeItem("dance.showing"); dom.window.localStorage.removeItem("dance.hidden-pieces") }

    private lazy val canEdit: Signal[Boolean] = videoList.signal.map(_.flatMap(_.toOption).exists(_.canEdit)).distinct

    /** The pieces to choose among: leaders see every piece; dancers theirs (all, before picking). */
    private lazy val available: Signal[List[Piece]] = chosen.combineWith(canEdit).map { (c, edit) =>
      if edit || c.isEmpty then Butte.pieces else Butte.pieces.filter(p => c(p.id))
    }

    /** The music player's pieces: the ones you dance in or lead, plus one a link opened. Empty
      * until your pieces and leads have loaded, so the player doesn't hop pieces meanwhile.
      */
    private lazy val practicePieces: Signal[List[Piece]] = prefs.combineWith(videoList.signal).map {
      case (Some(p), Some(list)) =>
        val mine = p.pieces ++ list.toOption.fold(Set.empty[String])(_.leads) ++ Music.linked
        if mine.isEmpty then Butte.pieces else Butte.pieces.filter(x => mine(x.id))
      case _ => Nil
    }

    /** The pieces whose dates, videos, to-dos and links the page shows. */
    private lazy val shown: Signal[Set[String]] =
      chosen.map(c => if c.isEmpty then Butte.pieces.map(_.id).toSet else c).distinct

    private def perform(id: String, on: Boolean): Unit =
      saved.update(p => p.copy(pieces = if on then p.pieces + id else p.pieces - id, chosen = true))

    private val piecesOpen = Var(false)

    private def pieceSelector: HtmlElement =
      Sheet("Your pieces", piecesOpen.signal, () => piecesOpen.set(false),
        Text.hint("Turn on the pieces you dance in. The page shows their dates, videos and to-dos."),
        Butte.pieces.map { piece =>
          Settings.toggle(piece.name, chosen.map(_(piece.id)), on => perform(piece.id, on),
            if piece.style == piece.name then piece.when else s"${piece.style} · ${piece.when}")
            .amend(cls := s"piece-toggle piece-${piece.id}")
        },
        child.maybe <-- saved.signedIn.map(in => Option.when(!in)(
          Text.hint("Sign in to keep your pieces on all your devices.")
        )),
      )

    private val practiceOpen = Var(false)

    /** Practice: the music player (cues to jump to) or the leaders' videos. */
    private def practiceSheet: HtmlElement =
      def choice(icon: String, title: String, detail: String, part: Part) =
        button(
          typ := "button", cls := "practice-choice",
          span(cls := "practice-icon", icon),
          span(strong(title), span(cls := "hint", detail)),
          onClick --> (_ => { practiceOpen.set(false); tabs.go(part) }),
        )
      Sheet("Practice", practiceOpen.signal, () => practiceOpen.set(false),
        choice("🎵", "Music", "Jump to key spots in the song", Part.Music),
        choice("🎬", "Videos", "The leaders' teaching videos", Part.Videos),
      )

    /** A piece's name in its own color, the same everywhere on the page. */
    private def tag(p: Piece): HtmlElement = span(cls := s"pill piece-tag piece-${p.id}", p.name)

    private lazy val settings: Settings = Settings()(
      LeaderAdmin.view,
      Settings.section("Account",
        child.maybe <-- saved.signedIn.map(in => Option.when(!in)(
          Text.hint("Sign in to keep your pieces and to-dos on all your devices.")
        )),
        Actions(
          child <-- saved.signedIn.combineWith(tabs.signal).map { (in, _) =>
            if in then SignOut.link(cls := "button", "Sign out")
            else Button.link(SignIn.href, "Sign in")
          },
        ),
      ),
    )

    // --- the tabs --------------------------------------------------------------------------

    private enum Part:
      case Home, Videos, Schedule, Music
    private val tabs = HashTabs(Part.values.toList, _.toString.toLowerCase)

    def view: HtmlElement =
      load()
      div(
        // The music player takes the whole screen: no bar or tabs to mis-tap at rehearsal.
        cls("music-open") <-- tabs.is(Part.Music),
        AppBar.compact("Move the Butte", settings),
        onMountUnmountCallbackWithState(
          _ => dom.window.setInterval(() => now.set(js.Date.now()), 30 * 1000),
          (_, handle) => handle.foreach(dom.window.clearInterval),
        ),
        mainTag(
          cls := "butte",
          notice.view,
          child <-- tabs.signal.map {
            case Part.Home     => home
            case Part.Videos   => videos
            case Part.Music    => Music.view(practicePieces, () => tabs.go(Part.Home))
            case Part.Schedule => div(
              child <-- now.signal.combineWith(chosen).map((t, c) => pieceCards(t, c)),
              child.maybe <-- shown.map(ids => CalendarFeed.forPieces(ids).map(subscription)),
              schedule,
              Text.muted(cls := "footer",
                s"Updated ${long(Butte.updated)}. News lands in the WhatsApp group first; this page is the tidy version. ",
                children <-- shown.map(c => Butte.links.filter(_.piece.forall(c)).map(l =>
                  span(a(href := l.url, target := "_blank", rel := "noopener", l.title), " "))),
              ),
            )
          },
        ),
        BottomTabs(
          BottomTabs.Tab("Home", "🏠", tabs.is(Part.Home), () => tabs.go(Part.Home)),
          BottomTabs.Tab("Practice", "🎧", tabs.signal.map(t => t == Part.Videos || t == Part.Music), () => practiceOpen.set(true)),
          BottomTabs.Action("Create", "+", () => openCreate()),
          BottomTabs.Tab("Pieces", "🎭", Val(false), () => piecesOpen.set(true)),
          BottomTabs.Tab("Schedule", "📅", tabs.is(Part.Schedule), () => tabs.go(Part.Schedule)),
        ),
        createSheet,
        pieceSelector,
        practiceSheet,
        calendarSheet,
      )

    private def home: HtmlElement =
      div(
        child <-- now.signal.map(countdown),
        child <-- prefs.map(_.map(_.needsPiecePrompt)).distinct.map {
          case None        => Text.muted("Loading…")
          case Some(true)  => pickPrompt
          case Some(false) => emptyNode
        },
        child <-- now.signal.combineWith(shown).map((t, sh) => nextUp(t, sh)),
        todos,
      )

    /** Before someone has said which pieces they're in. */
    private def pickPrompt: HtmlElement =
      Card(cls := "pick-prompt",
        h3("Which pieces are you in?"),
        Text.muted("Pick yours and the page shows just their dates, videos and to-dos."),
        Actions(
          Button.primary("Pick your pieces", onClick --> (_ => piecesOpen.set(true))),
          Button("Skip", onClick --> (_ => saved.update(_.copy(chosen = true)))),
        ),
      )

    // --- the countdown ---------------------------------------------------------------------

    private def countdown(t: Double): HtmlElement =
      countdownShow(t) match
        case None =>
          div(cls := "hero", div(cls := "big", "That's a wrap"), div(cls := "sub", "Thanks for dancing."))
        case Some(show) =>
          val n = daysFrom(t, ms(show.start))
          val big = n match
            case 0 => if show.id == "matinee" then "Today" else "Tonight"
            case 1 => "Tomorrow"
            case _ => s"$n days"
          val what = if show.id == Butte.opening.id then "until opening night" else s"until the ${show.title.toLowerCase}"
          div(cls := "hero",
            div(cls := "big", big),
            div(cls := "label", if n <= 1 then show.title else what),
            div(cls := "sub", s"${day(ms(show.start))} · call ${time(ms(show.start))} · ${show.place.name}"),
          )

    // --- rehearsals left, per piece --------------------------------------------------------

    /** One card: a row per piece, and where they all rehearse once, not on every date. */
    private def pieceCards(t: Double, c: Set[String]): Node =
      val milestone = Butte.events.find(e => e.kind != Kind.Rehearsal && ms(e.start) > t)
      val pieces = Butte.pieces.filter(p => c(p.id))
      if pieces.isEmpty then emptyNode
      else Card(cls := "pieces",
        h3("Rehearsals left"),
        pieces.map { piece =>
          val left = Butte.events.filter(e => e.kind == Kind.Rehearsal && e.pieces(piece.id) && ms(e.end) > t)
          val before = milestone.filter(_ => left.nonEmpty).map(m =>
            s" · ${left.count(e => ms(e.start) < ms(m.start))} before the ${m.title.toLowerCase}")
          div(cls := s"piece piece-${piece.id}",
            div(cls := "count", left.size.toString),
            div(strong(piece.name), Text.muted(piece.when + before.getOrElse(""))),
          )
        },
        Text.muted(cls := "venue", "All at ",
          a(href := Butte.Gunnison.mapUrl, target := "_blank", rel := "noopener", s"${Butte.Gunnison.name}, ${Butte.Gunnison.town}")),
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
            Option.unless(on)(div(Button.quiet("Add to calendar", cls := "calendar-link", onClick --> (_ => calendarEvent.set(Some(e)))))),
          )

    private val calendarEvent = Var(Option.empty[Event])

    private def calendarSheet: HtmlElement =
      Sheet("Add to calendar", calendarEvent.signal.map(_.nonEmpty), () => calendarEvent.set(None),
        child.maybe <-- calendarEvent.signal.map(_.map { e =>
          val entry = CalendarEntry(e)
          val query = List(
            "text" -> entry.title, "dates" -> s"${entry.start}/${entry.end}",
            "location" -> entry.location, "details" -> entry.notes,
          ).map((key, value) => s"$key=${js.URIUtils.encodeURIComponent(value)}").mkString("&")
          div(
            strong(e.title),
            Text.hint(s"${day(ms(e.start))} · ${hours(e)}"),
            Actions(
              Button.link(s"https://calendar.google.com/calendar/render?action=TEMPLATE&$query", "Google Calendar",
                target := "_blank", rel := "noopener noreferrer"),
              Button.link(s"/calendar/${e.id}.ics", "Apple Calendar or other"),
            ),
            Text.hint("This saves one date. Check the app for schedule changes."),
          )
        }),
      )

    /** Subscribe once to your pieces. Changing pieces later needs a new subscription. */
    private def subscription(feed: CalendarFeed): HtmlElement =
      val open = Var(false)
      val copied = Var(false)
      val google = Var(false)
      val googlePath = "/api/calendar/google"
      val title = "Subscribe to my schedule"
      val url = dom.window.location.origin + feed.path
      Http.get[Set[String]](googlePath).foreach(result => google.set(result.exists(_(feed.file))))
      def copyLink(): Unit =
        Try(dom.window.navigator.clipboard.writeText(url).toFuture).fold(Future.failed, identity).onComplete {
          case scala.util.Success(_) => copied.set(true)
          case scala.util.Failure(_) => dom.window.prompt("Copy this calendar link", url): Unit
        }
      div(cls := "subscription",
        Button(title, cls := "subscribe", onClick --> (_ => { copied.set(false); open.set(true) })),
        Sheet(title, open.signal, () => open.set(false),
          strong(feed.label),
          Text.hint("Includes rehearsals, showings and show calls. Changes appear when your calendar refreshes."),
          div(cls := "create-choices",
            child.maybe <-- google.signal.map(enabled => Option.when(enabled)(
              form(htmlAttr("method", StringAsIsCodec) := "post", htmlAttr("action", StringAsIsCodec) := s"$googlePath/${feed.file}",
                button(typ := "submit", cls := "button", "Subscribe with Google")),
            )),
            Button.link(s"webcal://${dom.window.location.host}${feed.path}", "Open Apple Calendar"),
            Button(aria.live := "polite", child.text <-- copied.signal.map(if _ then "Link copied" else "Copy calendar link"),
              onClick --> (_ => copyLink())),
          ),
          Text.hint(child.text <-- google.signal.map {
            case true => "Google will ask to manage your calendar list. We only add this schedule."
            case false => "For Google Calendar, add the link on a computer under Other calendars → From URL."
          }),
        ),
      )

    // --- the schedule ----------------------------------------------------------------------

    private def schedule: HtmlElement =
      div(
        child <-- now.signal.combineWith(shown, showPast.signal).map { (t, sh, past) =>
          val mine = Butte.events.filter(_.involves(sh))
          val (done, coming) = mine.partition(e => ms(e.end) <= t)
          val listed = if past then mine else coming
          div(
            listed.groupBy(e => month(ms(e.start))).toList.sortBy((_, es) => es.head.start).map { (m, es) =>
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
      val pieces = e.pieces.toList.flatMap(Butte.piece)
      // A plain rehearsal is just its piece's pill. Keep custom titles and the full title on Home.
      val title = pieces match
        case piece :: Nil if e.title == s"${piece.name} rehearsal" => None
        case _ => Some(e.title)
      li(cls := s"event ${e.kind.toString.toLowerCase}", cls := (if past then "past" else ""),
        div(cls := "when",
          div(cls := "date", relative(t, ms(e.start))),
          div(cls := "time", hours(e)),
        ),
        div(cls := "what",
          title.map(strong(_)),
          pieces.map(tag),
          // Rehearsals are all at the arts center; the card above says so once.
          Option.unless(e.kind == Kind.Rehearsal && e.place == Butte.Gunnison)(
            div(a(href := e.place.mapUrl, target := "_blank", rel := "noopener", cls := "place", e.place.name))),
          Option.when(e.note.nonEmpty)(div(cls := "detail", e.note)),
        ),
      )

    // --- create ---------------------------------------------------------------------------

    private enum Create:
      case Choose, Personal, ForDancers, Video

    private val creating = Var(Option.empty[Create])

    private def openCreate(): Unit =
      val leader = todoList.now().flatMap(_.toOption).exists(_.canEdit) ||
        videoList.now().flatMap(_.toOption).exists(_.canEdit)
      creating.set(Some(if leader then Create.Choose else Create.Personal))

    private def closeCreate(): Unit =
      creating.set(None)

    private def added(part: Part): Unit =
      closeCreate()
      tabs.go(part)

    private def createSheet: HtmlElement =
      Sheet("Create", creating.signal.map(_.nonEmpty), () => closeCreate(),
        child <-- creating.signal.map {
          case None => emptyNode
          case Some(Create.Choose) =>
            def choice(label: String, kind: Create) = Button(label, onClick --> (_ => creating.set(Some(kind))))
            div(cls := "create-choices",
              choice("To-do for me", Create.Personal),
              child.maybe <-- todoList.signal.map(list =>
                Option.when(list.flatMap(_.toOption).exists(_.canEdit))(choice("Post a to-do for dancers", Create.ForDancers))),
              child.maybe <-- canEdit.map(edit => Option.when(edit)(choice("Add a video", Create.Video))),
            )
          case Some(Create.Personal) => personalForm
          case Some(Create.ForDancers) => todoForm(TodoDraft(None, "", ""))
          case Some(Create.Video) =>
            div(child <-- shown.map { ids =>
              val mine  = leadPieces(videoList.now().flatMap(_.toOption).map(_.leads), "")
              val piece = mine.find(p => ids(p.id)).orElse(mine.headOption).getOrElse(Butte.pieces.head)
              addVideoForm(piece.id)
            })
        },
      )

    /** A request belongs to its own form. If the user dismisses it while saving, refresh
      * the list but leave any new form and the current tab alone.
      */
    private final class Submission:
      private val busy = Var(false)
      private val errors = Notice()
      private var mounted = true

      def send[A](request: => Future[Either[String, A]])(refresh: => Unit)(finish: => Unit): Unit =
        if !busy.now() then
          busy.set(true)
          errors.clear()
          request.foreach { result =>
            busy.set(false)
            result match
              case Left(err) => if mounted then errors.fail(err) else notice.fail(err)
              case Right(_) =>
                if mounted then finish
                refresh
          }

      def controls(label: String, cancel: () => Unit): HtmlElement =
        div(
          onUnmountCallback(_ => mounted = false),
          errors.view,
          Actions(
            button(typ := "submit", cls := "button primary", disabled <-- busy.signal,
              child.text <-- busy.signal.map(if _ then "Saving…" else label)),
            Button("Cancel", onClick --> (_ => cancel()), disabled <-- busy.signal),
          ),
        )

    private def personalForm: HtmlElement =
      val text  = Var("")
      val piece = Var("")
      def add(): Unit =
        val value = text.now().trim
        if value.nonEmpty then
          val id = s"${js.Date.now().toLong}-${(math.random() * 1e6).toInt}"
          saved.update(p => p.copy(own = p.own :+ OwnTodo(id, value, piece = pieceOf(piece.now()))))
          added(Part.Home)
      form(cls := "add-todo",
        onSubmit.preventDefault --> (_ => add()),
        Field("To-do for me", input(typ := "text", required := true, maxLength := Prefs.MaxText,
          placeholder := "Buy knee pads", onInput.mapToValue --> text.writer)),
        child <-- available.map(ps => Field("Piece", piecePicker("No piece", ps, piece.now(), piece.set))),
        Actions(
          button(typ := "submit", cls := "button primary", "Add", disabled <-- text.signal.map(_.trim.isEmpty)),
          Button("Cancel", onClick --> (_ => closeCreate())),
        ),
      )

    // --- videos ----------------------------------------------------------------------------

    private val playsInline  = htmlAttr("playsinline", BooleanAsAttrPresenceCodec)
    private val showControls = htmlAttr("controls", BooleanAsAttrPresenceCodec)
    private val autoplay     = htmlAttr("autoplay", BooleanAsAttrPresenceCodec)

    /** Every video, and whether this person may change them; None until it loads. */
    private val videoList    = Var(Option.empty[Either[String, VideoList]])
    private val editing      = Var(Option.empty[Draft])
    private val videoNotice  = Notice()
    /** The video (and moment or loop) a shared link opened, until its player takes it. */
    private val linkedClip: Var[Option[(String, Clip)]] = Var(Try {
      val q = new dom.URLSearchParams(dom.window.location.search)
      Clip.parse(k => Option(q.get(k)))
    }.toOption.flatten)
    /** The videos this phone keeps (id → version). */
    private val onPhone      = Var(Map.empty[String, String])

    private val OpenedVideosKey = "dance.openedVideos"
    private var openedVideos = stored(OpenedVideosKey).flatMap(_.fromJson[Set[String]].toOption).getOrElse(Set.empty)

    /** The edit form as it stands. */
    private case class Draft(id: String, piece: String, title: String):
      def edit: VideoEdit = VideoEdit(piece, title)

    private var recheck = Option.empty[Int]

    /** While the server is still making a video, look again every 10 seconds. */
    private def loadVideos(): Unit = Http.get[VideoList]("/api/videos").foreach { r =>
      videoList.set(Some(r))
      recheck.foreach(dom.window.clearTimeout)
      recheck = None
      r.foreach { list =>
        val ready = list.videos.filter(_.version.nonEmpty).map(v => v.id -> v.version).toMap
        VideoFiles.tidy(ready)
        VideoFiles.saved.foreach(have => onPhone.set(have.filter((id, version) => ready.get(id).contains(version))))
        if list.videos.exists(_.processing) then recheck = Some(dom.window.setTimeout(() => loadVideos(), 10000))
      }
    }

    private def videos: HtmlElement =
      div(cls := "videos-tab",
        videoNotice.view,
        child <-- videoList.signal.combineWith(shown, editing.signal).map {
          case (None, _, _)                    => Text.muted("Loading videos…")
          case (Some(Left(err)), _, _)         => Text.error(s"Couldn't load the videos: $err")
          case (Some(Right(list)), sh, draft) =>
            // A shared link's video shows even when its piece isn't one of yours.
            val linked = linkedClip.now().map(_._1)
            val listed = list.videos.filter(v => sh(v.piece) || linked.contains(v.id))
            div(
              if listed.isEmpty then Text.muted(
                if list.videos.isEmpty then "No videos yet. The leaders' rehearsal videos will show up here for the pieces you pick."
                else "No videos for the pieces showing.")
              else
                val showing = listed.map(_.id)
                div(cls := "videos", listed.map(v =>
                  draft match
                    case Some(d) if d.id == v.id => editForm(d)
                    case _                       => video(v, list, showing, linkedClip.now().collect { case (id, c) if id == v.id => c })
                ))
            )
        },
      )

    private def startEditing(v: Video): Unit =
      videoNotice.clear()
      editing.set(Some(Draft(v.id, v.piece, v.title)))

    /** Trade places with the neighbour among the videos showing: at once here, then saved. */
    private def move(v: Video, other: String): Unit =
      videoList.update(_.map(_.map { list =>
        val ids = list.videos.map(_.id)
        val (i, j) = (ids.indexOf(v.id), ids.indexOf(other))
        if i < 0 || j < 0 then list
        else list.copy(videos = list.videos.updated(i, list.videos(j)).updated(j, list.videos(i)))
      }))
      Http.act(s"/api/videos/${v.id}/swap/$other").foreach {
        case Left(err) => videoNotice.fail(err); loadVideos()
        case Right(_)  => videoNotice.clear()
      }

    /** Gone at once, for everyone; Undo puts it back where it was. */
    private def remove(v: Video): Unit =
      Http.remove(s"/api/videos/${v.id}").foreach {
        case Left(err) => videoNotice.fail(err)
        case Right(_) =>
          videoNotice.clear(); loadVideos()
          Undo.offer(s"Removed “${v.title}”") {
            Http.act(s"/api/videos/${v.id}/restore").foreach(r => { videoNotice.report(r); loadVideos() })
          }
      }

    /** For leaders: upload a rehearsal recording. The server puts the piece's clean song over it. */
    private def addVideoForm(startPiece: String): HtmlElement =
      val piece    = Var(startPiece)
      val file     = Var(Option.empty[dom.File])
      val title    = Var("")
      val sent     = Var(Option.empty[Double]) // upload progress, while uploading
      val problem  = Var(Option.empty[String])
      def upload(): Unit = file.now() match
        case None => problem.set(Some("Pick the video first."))
        case Some(f) if sent.now().isEmpty =>
          problem.set(None); sent.set(Some(0))
          VideoUploads.send(f, piece.now(), title.now(), p => sent.set(Some(p))).foreach { result =>
            sent.set(None)
            result match
              case Left(e)  => problem.set(Some(e))
              case Right(_) => videoNotice.clear(); loadVideos(); added(Part.Videos)
          }
        case _ => ()
      Card(cls := "video-form",
        h3("Add a video"),
        form(
          onSubmit.preventDefault --> (_ => upload()),
          Field("Piece", select(
            leadPieces(videoList.now().flatMap(_.toOption).map(_.leads), startPiece)
              .map(p => option(value := p.id, p.name, selected := p.id == startPiece)),
            onChange.mapToValue --> piece,
          )),
          div(cls := "field-group",
            htmlTag("label")(cls := "button video-pick", cls("disabled") <-- sent.signal.map(_.nonEmpty),
              child.text <-- file.signal.map(_.fold("Choose the recording")(f => s"${f.name} · ${Video.megabytes(f.size.toLong)}")),
              input(typ := "file", accept := "video/*", cls := "visually-hidden", disabled <-- sent.signal.map(_.nonEmpty),
                inContext(el => onChange --> { _ =>
                  val files = el.ref.files
                  if files != null && files.length > 0 then
                    file.set(Some(files(0)))
                    if title.now().trim.isEmpty then title.set(Video.titleFrom(files(0).name))
                })),
            ),
            p(cls := "hint", "Straight from the phone that filmed it. The piece's song is found in the recording and put over it, clean, so the room noise goes. If the song isn't in it, it keeps its own sound."),
          ),
          Field("Title",
            input(typ := "text", required := true, maxLength := Video.MaxTitle, placeholder := "Walk-on with counts",
              controlled(value <-- title.signal, onInput.mapToValue --> title))),
          child.maybe <-- sent.signal.map(_.map(p =>
            div(cls := "upload-progress", role := "progressbar", aria.valueNow := math.round(p * 100).toDouble,
              div(cls := "upload-bar", width := s"${math.round(p * 100)}%"),
              span(s"Uploading… ${math.round(p * 100)}%")))),
          child.maybe <-- problem.signal.map(_.map(e => Text.error(e))),
          div(cls := "actions",
            Button.primary("Upload", typ := "submit", disabled <-- sent.signal.map(_.nonEmpty)),
            Button("Cancel", onClick --> (_ => closeCreate()), disabled <-- sent.signal.map(_.nonEmpty)),
          ),
        ),
      )

    /** Renaming a video, or moving it to another piece. */
    private def editForm(start: Draft): HtmlElement =
      val draft = Var(start)
      val submission = new Submission
      def save(): Unit =
        submission.send(Http.put[Video](s"/api/videos/${start.id}", draft.now().edit.toJson))(loadVideos()) {
          videoNotice.clear(); editing.set(None)
        }
      Card(cls := "video-form",
        h3("Edit video"),
        form(
          onSubmit.preventDefault --> (_ => save()),
          Field("Piece", select(
            leadPieces(videoList.now().flatMap(_.toOption).map(_.leads), start.piece)
              .map(p => option(value := p.id, p.name, selected := p.id == start.piece)),
            onChange.mapToValue --> (s => draft.update(_.copy(piece = s))),
          )),
          Field("Title",
            input(typ := "text", required := true, maxLength := Video.MaxTitle, defaultValue := start.title,
              onInput.mapToValue --> (s => draft.update(_.copy(title = s))))),
          submission.controls("Save", () => editing.set(None)),
        ),
        // Removing lives here rather than under every video; Undo brings it back.
        videoList.now().flatMap(_.toOption).flatMap(_.videos.find(_.id == start.id)).map(v =>
          div(cls := "video-actions", Button.quiet("Remove video", cls := "remove-video", onClick --> (_ => { editing.set(None); remove(v) })))),
      )

    /** The poster and title share a tap target: the first tap downloads the video to the phone
      * (once), then it plays from there. Only the player needs the full width.
      */
    private def video(v: Video, list: VideoList, showing: List[String], clip: Option[Clip]): HtmlElement =
      enum State:
        case Idle
        case Getting(progress: Double)
        case Playing(url: String)
        case Failed(message: String)
      val state  = Var[State](State.Idle)
      val resume = Playback.resume(v)
      val isNew  = list.recentIds(v.id) && !openedVideos(v.id) && resume.isEmpty
      val name   = v.title + Butte.piece(v.piece).fold("")(p => s" (${p.name})")
      def play(): Unit = if !v.processing && v.version.nonEmpty then
        if list.recentIds(v.id) then
          openedVideos = openedVideos.intersect(list.recentIds) + v.id
          Try(dom.window.localStorage.setItem(OpenedVideosKey, openedVideos.toJson))
        state.set(State.Getting(0))
        VideoFiles.get(v, p => state.set(State.Getting(p))).onComplete {
          case scala.util.Success(blob) =>
            onPhone.update(_ + (v.id -> v.version))
            state.set(State.Playing(dom.URL.createObjectURL(blob)))
          case scala.util.Failure(e) => state.set(State.Failed(e.getMessage))
        }
      // A shared link: take it once, so a reload of the list doesn't start it again, and fetch the video.
      clip.foreach { _ =>
        linkedClip.set(None)
        Try(dom.window.history.replaceState(null, "", dom.window.location.pathname + dom.window.location.hash))
        play()
      }
      def caption: HtmlElement =
        span(cls := "video-caption", strong(v.title),
          span(Butte.piece(v.piece).map(tag), Option.when(isNew)(small(cls := "video-new", "New"))),
          if v.processing then small(cls := "muted", "Putting the song over it… a few minutes")
          else small(cls := "muted",
            child.text <-- state.signal.combineWith(onPhone.signal).map {
              case (State.Getting(p), _)                   => s"Saving to this phone… ${math.round(p * 100)}%"
              case (_, have) if have.get(v.id).contains(v.version) => resume.fold("On this phone")(Playback.label)
              case _                                         => s"Tap to save to this phone · ${Video.megabytes(v.size)}"
            }),
          Option.when(v.note.nonEmpty)(small(cls := "muted video-note", v.note)))
      div(cls := "video",
        child <-- state.signal.map {
          case State.Playing(url) =>
            val speed = Var(1.0)
            var player = Option.empty[dom.html.Video]
            // Looping a part to drill it: `mark` is its start while waiting for the end.
            val loop  = Var(clip.flatMap(c => c.to.map(c.from -> _)))
            val mark  = Var(Option.empty[Double])
            var frame = 0
            def now: Double = player.fold(0.0)(_.currentTime)
            def jump(t: Double): Unit = player.foreach(_.currentTime = math.max(0, t))
            def shared: Clip = loop.now().fold(Clip(mark.now().getOrElse(math.floor(now))))((a, b) => Clip(a, Some(b)))
            div(
              videoTag(
                src := url, showControls := true, autoplay := true, playsInline := true,
                onMountUnmountCallback(
                  ctx => {
                    val el = ctx.thisNode.ref.asInstanceOf[dom.html.Video]
                    player = Some(el)
                    clip.fold(resume.foreach(t => el.currentTime = t))(c => el.currentTime = c.from)
                    Playback.track(v, el)
                    def tick(): Unit =
                      loop.now().foreach((a, b) => Clip.loopBack(el.currentTime, a, b).foreach(t => el.currentTime = t))
                      frame = dom.window.requestAnimationFrame(_ => tick())
                    tick()
                    if clip.isDefined then dom.window.setTimeout(() => el.scrollIntoView(false), 300): Unit
                  },
                  _ => { dom.window.cancelAnimationFrame(frame); dom.URL.revokeObjectURL(url) },
                ),
                inContext(el => speed.signal --> (s => el.ref.asInstanceOf[dom.html.Video].playbackRate = s)),
              ),
              div(cls := "video-heading", caption,
                div(cls := "video-speeds", role := "group", aria.label := "Speed",
                  List(1.0 -> "1×", 0.75 -> "¾×", 0.5 -> "½×").map((s, label) =>
                    Button.quiet(label, cls("active") <-- speed.signal.map(_ == s), aria.label := s"Play at $label speed",
                      onClick --> (_ => speed.set(s)))),
                  ShareApp.link("Share a link to this part", s"${v.title} · ${shared.label}",
                    dom.window.location.origin + "/" + Clip.query(v.id, shared)))),
              loopRow(loop, mark, () => now, jump, () => player.foreach(_.play(): Unit)),
              // Where everyone is, in step: the video's time is this far into the song.
              v.songOffset.map(o => StageMap.view(v.piece, () => player.map(_.currentTime + o),
                Some(FormationEditor.Sound(() => player.foreach(_.pause()),
                  t => player.foreach { p => p.currentTime = math.max(0, t - o); p.play(): Unit },
                  () => player.filterNot(_.paused).map(_.currentTime + o))))),
            )
          case other =>
            button(typ := "button", cls := "video-preview", disabled := v.processing,
              aria.label := (if v.processing then s"$name, still being made" else if isNew then s"Play new video: $name" else s"Play $name"),
              span(cls := "thumb",
                Option.when(v.version.nonEmpty)(img(src := s"/api/videos/${v.id}/poster?v=${v.version}", alt := "")),
                span(cls := "play", aria.hidden := true, other match
                  case State.Getting(_) => "…"
                  case _                => if v.processing then "⏳" else "▶"),
              ),
              caption,
              onClick --> (_ => play()))
        },
        child.maybe <-- state.signal.map {
          case State.Failed(e) => Some(Text.error(e))
          case _               => None
        },
        if list.leads(v.piece) then
          def arrow(symbol: String, label: String, by: Int) =
            val other = Video.neighbour(showing, v.id, by)
            Button.quiet(symbol, cls := "move-video", aria.label := s"$label: $name", disabled := other.isEmpty,
              onClick --> (_ => other.foreach(move(v, _))))
          div(cls := "video-actions",
            Button.quiet("Edit", aria.label := s"Edit $name", onClick --> (_ => startEditing(v))),
            arrow("↑", "Move up", -1),
            arrow("↓", "Move down", 1),
          )
        else emptyNode,
      )

    /** Drilling a part: mark where it starts, then where it ends, and it plays round and round. */
    private def loopRow(loop: Var[Option[(Double, Double)]], mark: Var[Option[Double]], now: () => Double,
        jump: Double => Unit, play: () => Unit): HtmlElement =
      def end(label: String, value: ((Double, Double)) => Double, set: (Double, Double, Double) => (Double, Double)) =
        span(cls := "video-loop-end", aria.label := label,
          Button(cls := "small video-loop-nudge", "−", aria.label := s"$label half a second earlier",
            onClick --> (_ => loop.update(_.map(l => set(l._1, l._2, -Clip.Nudge))))),
          span(cls := "video-loop-time", child.text <-- loop.signal.map(_.fold("")(l => Clip.time(value(l))))),
          Button(cls := "small video-loop-nudge", "+", aria.label := s"$label half a second later",
            onClick --> (_ => loop.update(_.map(l => set(l._1, l._2, Clip.Nudge))))))
      div(cls := "video-loop",
        child <-- loop.signal.map(_.isDefined).combineWith(mark.signal).distinct.map {
          case (true, _) => div(cls := "video-loop-row",
            span(cls := "video-loop-icon", aria.hidden := true, "⟲"),
            end("Loop start", _._1, (a, b, d) => (math.max(0, math.min(a + d, b - Clip.Shortest)), b)),
            span("–"),
            end("Loop end", _._2, (a, b, d) => (a, math.max(b + d, a + Clip.Shortest))),
            Button(cls := "small video-loop-stop", "✕", aria.label := "Stop looping", onClick --> (_ => loop.set(None))))
          case (false, Some(a)) => div(cls := "video-loop-row",
            span(s"⟲ Loop from ${Clip.time(a)}"),
            Button.primary(cls := "small", "…to here", onClick --> { _ =>
              val b = now()
              val (from, to) = if b >= a + Clip.Shortest then (a, b) else (a, a + 8)
              mark.set(None); loop.set(Some(from -> to)); jump(from); play()
            }),
            Button(cls := "small", "Cancel", onClick --> (_ => mark.set(None))))
          case _ => div(cls := "video-loop-row",
            Button(cls := "small", "⟲ Loop from here", onClick --> (_ => mark.set(Some(now())))))
        })

    // --- to-dos ----------------------------------------------------------------------------

    /** The leaders' to-dos, and whether this person may change them; None until it loads. */
    private val todoList    = Var(Option.empty[Either[String, TodoList]])
    private val todoNotice  = Notice()
    /** The leaders' to-do being written: `id` None for a new one. */
    private case class TodoDraft(id: Option[String], text: String, piece: String)
    private val todoDraft   = Var(Option.empty[TodoDraft])

    private def loadTodos(): Unit = Http.get[TodoList]("/api/todos").foreach(r => todoList.set(Some(r)))

    private def pieceOf(value: String): Option[String] = Option(value).filter(_.nonEmpty)

    /** The pieces a leader may post for, plus `keep` (the one an edit starts on). */
    private def leadPieces(leads: Option[Set[String]], keep: String): List[Piece] =
      Butte.pieces.filter(p => leads.forall(_(p.id)) || p.id == keep)

    /** Personal reminders can have no piece. */
    private def piecePicker(none: String, pieces: List[Piece], start: String, onPick: String => Unit): HtmlElement =
      select(cls := "piece-picker", aria.label := "Piece",
        option(value := "", none, selected := start.isEmpty),
        pieces.map(p => option(value := p.id, p.name, selected := p.id == start)),
        onChange.mapToValue --> onPick,
      )

    /** Keep the disclosure mounted while its rows change, including when a leader edits one. */
    private def todoGroup(title: String, rows: Signal[List[(Boolean, HtmlElement)]]): HtmlElement =
      val groups = rows.map(_.partition(_._1))
      val completed = groups.map(_._1.map(_._2))
      sectionTag(
        hidden <-- rows.map(_.isEmpty),
        h2(title),
        children <-- groups.map(_._2.map(_._2)),
        child.maybe <-- completed.map(_.nonEmpty).distinct.map { any =>
          Option.when(any)(detailsTag(cls := "completed",
            summaryTag(child.text <-- completed.map(items => s"Completed (${items.size})")),
            children <-- completed,
          ))
        },
      )

    private def todos: HtmlElement =
      div(
        cls := "todos",
        todoNotice.view,
        todoGroup("From your leaders", prefs.combineWith(shown, todoList.signal, todoDraft.signal).map { (p, c, list, draft) =>
          val done    = p.map(_.done).getOrElse(Set.empty)
          val posted  = list.flatMap(_.toOption)
          val leads   = posted.fold(Set.empty[String])(_.leads)
          val leaders = posted.toList.flatMap(_.todos).filter(_.piece.forall(c)).map { t =>
            // Their own pieces' to-dos; one for everyone takes leading every piece.
            val edit = t.piece.fold(leads == PieceLeader.all)(leads)
            val row = draft.filter(_.id.contains(t.id)) match
              case Some(d) => todoForm(d)
              case None => todoRow(t.text, done(t.id), t.piece,
                on => saved.update(p => p.copy(done = if on then p.done + t.id else p.done - t.id)),
                Option.when(edit)(() => removePosted(t)),
                Option.when(edit)(() => todoDraft.set(Some(TodoDraft(Some(t.id), t.text, t.piece.getOrElse(""))))))
            done(t.id) -> row
          }
          val failed = list.collect { case Left(err) => false -> Text.error(s"Couldn't load the leaders' to-dos: $err") }
          failed.toList ++ leaders
        }),
        todoGroup("Only for me", prefs.combineWith(shown).map { (p, c) =>
          val own = p.map(_.own).getOrElse(Nil).filter(_.piece.forall(c))
          own.map { t =>
            t.done -> todoRow(t.text, t.done, t.piece,
              on => saved.update(p => p.copy(own = p.own.map(o => if o.id == t.id then o.copy(done = on) else o))),
              Some(() => removeOwn(t)), None)
          }
        }),
      )

    /** Posting or editing one of the leaders' to-dos. */
    private def todoForm(start: TodoDraft): HtmlElement =
      val draft = Var(start)
      val submission = new Submission
      def save(): Unit =
        val d    = draft.now()
        val body = TodoForm(d.text, pieceOf(d.piece)).toJson
        submission.send(d.id match
          case None     => Http.post[Todo]("/api/todos", body)
          case Some(id) => Http.put[Todo](s"/api/todos/$id", body)
        )(loadTodos()) {
          todoNotice.clear()
          if d.id.isEmpty then added(Part.Home) else todoDraft.set(None)
        }
      Card(cls := "todo-form",
        h3(if start.id.isEmpty then "Post a to-do for dancers" else "Edit to-do"),
        form(
          onSubmit.preventDefault --> (_ => save()),
          Field("To-do",
            input(typ := "text", required := true, maxLength := Prefs.MaxText, placeholder := "Bring knee pads to Friday's rehearsal",
              defaultValue := start.text, onInput.mapToValue --> (t => draft.update(_.copy(text = t))))),
          div(cls := "todo-piece",
            strong("Piece"),
            div(cls := "chips", role := "radiogroup", aria.label := "Piece",
              leadPieces(todoList.now().flatMap(_.toOption).map(_.leads), start.piece).map(p =>
                label(cls := "chip",
                  input(typ := "radio", nameAttr := "piece", value := p.id, required := true,
                    checked := start.piece == p.id, onChange --> (_ => draft.update(_.copy(piece = p.id)))),
                  p.name,
                )),
            ),
          ),
          submission.controls(if start.id.isEmpty then "Post" else "Save",
            () => if start.id.isEmpty then closeCreate() else todoDraft.set(None),
          ),
        ),
      )

    /** Gone at once, for everyone; Undo puts it back where it was. */
    private def removePosted(t: Todo): Unit =
      Http.remove(s"/api/todos/${t.id}").foreach {
        case Left(err) => todoNotice.fail(err)
        case Right(_) =>
          todoNotice.clear(); loadTodos()
          Undo.offer("To-do removed") {
            Http.act(s"/api/todos/${t.id}/restore").foreach(r => { todoNotice.report(r); loadTodos() })
          }
      }

    /** Gone at once; Undo puts it back in its place. */
    private def removeOwn(t: OwnTodo): Unit =
      val at = saved.now().own.indexWhere(_.id == t.id)
      saved.update(p => p.copy(own = p.own.filterNot(_.id == t.id)))
      Undo.offer("To-do removed")(saved.update(p =>
        if p.own.exists(_.id == t.id) then p else p.copy(own = p.own.patch(at.max(0).min(p.own.size), List(t), 0))
      ))

    private def todoRow(
      text: String, done: Boolean, piece: Option[String], toggle: Boolean => Unit, remove: Option[() => Unit], edit: Option[() => Unit],
    ): HtmlElement =
      val box = input(typ := "checkbox", checked := done, onClick.mapToChecked --> toggle)
      def words: List[HtmlElement] = span(text) :: piece.flatMap(Butte.piece).map(tag).toList
      div(cls := "todo", cls := (if done then "done" else ""),
        edit match
          // Leaders tap the words to edit; only the box ticks it off.
          case Some(e) => List(
            label(cls := "tick", box, aria.label := s"Done: $text"),
            button(typ := "button", cls := "todo-text editable", aria.label := s"Edit $text", words, onClick --> (_ => e())),
          )
          case None => List(label(box, span(cls := "todo-text", words))),
        remove.map(r => button(typ := "button", cls := "text-button remove", aria.label := s"Remove $text", "×", onClick --> (_ => r()))),
      )

