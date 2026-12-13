package com.billding.dance

import com.billding.platform.client.{Button, Field, Text, Undo}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.util.{Failure, Success, Try}

/** Rehearsal music, run from one phone: big cue buttons that jump to a key spot (with a lead-in)
  * and play. The song stays on this phone (IndexedDB) and so do the cues (localStorage); nothing
  * is uploaded. Pause/play and previous/next cue also work from the lock screen and speaker buttons.
  */
private[dance] object Music:
  private val StoreKey = "dance.music"

  private enum Song:
    case Loading, Missing
    case Ready(name: String)
    case Failed(message: String)

  private val setup    = Var(stored())
  private val song     = Var(Song.Loading)
  private val position = Var(0.0)
  private val duration = Var(0.0)
  private val playing  = Var(false)
  private val tapped   = Var(Option.empty[Cue])
  private val editing  = Var(false)
  private val problem  = Var(Option.empty[String])

  private def stored(): MusicSetup =
    Try(Option(dom.window.localStorage.getItem(StoreKey))).toOption.flatten
      .flatMap(_.fromJson[MusicSetup].toOption).getOrElse(MusicSetup())

  private def update(f: MusicSetup => MusicSetup): Unit =
    val next = f(setup.now())
    setup.set(next)
    Try(dom.window.localStorage.setItem(StoreKey, next.toJson)): Unit

  // --- the player ----------------------------------------------------------------------------

  private lazy val audio: dom.html.Audio =
    val a = dom.document.createElement("audio").asInstanceOf[dom.html.Audio]
    a.preload = "auto"
    def on(event: String)(f: => Unit): Unit = a.addEventListener(event, (_: dom.Event) => f)
    on("timeupdate")(position.set(a.currentTime))
    on("seeked")(position.set(a.currentTime))
    on("durationchange")(if !a.duration.isNaN then duration.set(a.duration))
    on("play") { playing.set(true); WakeLock.hold() }
    on("pause") { playing.set(false); WakeLock.release() }
    on("ended") { playing.set(false); WakeLock.release() }
    a

  private var objectUrl = Option.empty[String]

  private def use(name: String, blob: dom.Blob): Unit =
    objectUrl.foreach(dom.URL.revokeObjectURL)
    val url = dom.URL.createObjectURL(blob)
    objectUrl = Some(url)
    audio.src = url
    audio.load()
    song.set(Song.Ready(name))
    LockScreen.title(title(name))

  /** "uprising-official-cut.mp3" reads as "Uprising official cut". */
  private def title(name: String): String =
    name.replaceAll("\\.[A-Za-z0-9]{2,4}$", "").replaceAll("[-_]+", " ").trim.capitalize

  /** Load the song once, the first time the player opens. */
  private lazy val started: Unit =
    SongStore.persist()
    LockScreen.handlers()
    SongStore.load().onComplete {
      case Success(Some((name, blob))) => use(name, blob)
      case Success(None)               => song.set(Song.Missing)
      case Failure(e)                  => song.set(Song.Failed(s"Couldn't open the saved song (${e.getMessage}). Choose it again."))
    }

  private def choose(file: dom.File): Unit =
    use(file.name, file)
    SongStore.save(file).onComplete {
      case Success(_) => problem.set(None)
      case Failure(e) => problem.set(Some(s"Playing, but this phone wouldn't keep the song (${e.getMessage}). You'll need to choose it again next time."))
    }

  private def play(): Unit =
    val p = audio.asInstanceOf[js.Dynamic].play()
    if !js.isUndefined(p) then
      p.`catch`((e: js.Any) => problem.set(Some(s"Couldn't play: ${e.asInstanceOf[js.Dynamic].message}")))
    ()

  private def toggle(): Unit = if audio.paused then play() else audio.pause()

  private def seek(t: Double): Unit =
    val to = math.max(0, if duration.now() > 0 then math.min(t, duration.now()) else t)
    audio.currentTime = to
    position.set(to)

  /** Tap a cue: go to its lead-in and play. Tapping it again starts it over. */
  private def jump(c: Cue): Unit =
    tapped.set(Some(c))
    seek(setup.now().startFor(c))
    play()

  private def active: Option[Cue] = setup.now().active(audio.currentTime, tapped.now())

  private def mark(): Unit =
    val s = setup.now()
    val at = s.snap(audio.currentTime)
    val id = s"${js.Date.now().toLong}-${(math.random() * 1e6).toInt}"
    update(_.withCue(Cue(id, s"Cue ${s.cues.size + 1}", at)))

  private def remove(c: Cue): Unit =
    update(_.without(c.id))
    Undo.offer(s"Removed ${c.name}")(update(_.withCue(c)))

  // --- the page ------------------------------------------------------------------------------

  def view(close: () => Unit): HtmlElement =
    started
    val activeId: Signal[Option[String]] =
      position.signal.combineWith(setup.signal, tapped.signal).map((t, s, tp) => s.active(t, tp).map(_.id)).distinct
    val ready: Signal[Boolean] = song.signal.map { case Song.Ready(_) => true; case _ => false }.distinct

    div(
      cls := "music",
      div(
        cls := "music-head",
        Button.quiet("‹ Back", onClick --> (_ => close())),
        span(cls := "music-title", child.text <-- song.signal.map {
          case Song.Ready(name) => title(name)
          case _                => "Rehearsal music"
        }),
        child <-- ready.map(r =>
          if r then Button.quiet(child.text <-- editing.signal.map(if _ then "Done" else "Edit cues"), onClick --> (_ => editing.update(!_)))
          else span()
        ),
      ),
      child.maybe <-- problem.signal.map(_.map(m => Text.error(m))),
      child <-- song.signal.map {
        case Song.Loading   => Text.muted("Opening the song…")
        case Song.Missing   => div(cls := "music-empty",
                                 Text.hint("Choose the song once. It stays on this phone; nothing is uploaded."),
                                 chooser("Choose the song", primary = true))
        case Song.Failed(m) => div(Text.error(m), chooser("Choose the song", primary = true))
        case Song.Ready(_)  => div(
                                 child <-- editing.signal.map(if _ then editor else cueButtons(activeId)),
                                 setupPanel,
                                 playBar(activeId),
                               )
      },
    )

  private def cueButtons(activeId: Signal[Option[String]]): HtmlElement =
    div(
      cls := "cues",
      child.maybe <-- setup.signal.map(s => Option.when(s.cues.isEmpty)(
        Text.hint("No cues yet. Tap Edit cues, play the song, and tap Mark at each key spot.")
      )),
      children <-- setup.signal.map(_.cues).split(_.id)((id, _, cue) =>
        button(
          typ := "button",
          cls := "cue",
          cls("active") <-- activeId.map(_.contains(id)),
          onClick --> (_ => setup.now().cues.find(_.id == id).foreach(jump)),
          span(cls := "cue-name", child.text <-- cue.map(_.name)),
          span(cls := "cue-time", child.text <-- cue.map(c => MusicSetup.clock(c.at))),
        )
      ),
    )

  private def editor: HtmlElement =
    def change(id: String)(f: Cue => Cue): Unit =
      setup.now().cues.find(_.id == id).foreach(c => update(_.withCue(f(c))))
    div(
      cls := "cues editing",
      Text.hint("Play the song and tap Mark at each key spot. Marks land on the nearest beat; nudge them a count at a time. ▶ plays a cue with its lead-in."),
      Button.primary(cls := "cue-mark", "Mark here", onClick --> (_ => mark())),
      children <-- setup.signal.map(_.cues).split(_.id)((id, _, cue) =>
        div(
          cls := "cue-edit",
          input(
            typ := "text",
            aria.label := "Cue name",
            controlled(value <-- cue.map(_.name), onInput.mapToValue --> (v => change(id)(_.copy(name = v)))),
          ),
          Button(cls := "small", aria.label := "One count earlier", "−1", onClick --> (_ => change(id)(setup.now().nudge(_, -1)))),
          span(cls := "cue-time", child.text <-- cue.map(c => MusicSetup.clock(c.at, fine = true))),
          Button(cls := "small", aria.label := "One count later", "+1", onClick --> (_ => change(id)(setup.now().nudge(_, 1)))),
          Button(cls := "small", aria.label := "Play from this cue", "▶", onClick --> (_ => setup.now().cues.find(_.id == id).foreach(jump))),
          Button.quiet(aria.label := "Remove cue", "✕", onClick --> (_ => setup.now().cues.find(_.id == id).foreach(remove))),
        )
      ),
    )

  /** Out of the way: the lead-in, another song, and the beat grid. */
  private def setupPanel: HtmlElement =
    def number(label: String, hint: String, get: MusicSetup => Double, set: (MusicSetup, Double) => MusicSetup, ok: Double => Boolean) =
      Field(label, input(
        typ := "number", stepAttr := "any", inputMode := "decimal",
        defaultValue := get(setup.now()).toString,
        onChange.mapToValue --> (v => v.toDoubleOption.filter(ok).foreach(d => update(set(_, d)))),
      ), hint)

    htmlTag("details")(
      cls := "music-setup",
      htmlTag("summary")("Setup"),
      Field("Lead-in before a cue", select(
        controlled(
          value <-- setup.signal.map(_.leadCounts.toString),
          onChange.mapToValue --> (v => v.toIntOption.foreach(n => update(_.copy(leadCounts = n)))),
        ),
        MusicSetup.LeadChoices.map((n, label) => option(value := n.toString, label)),
      )),
      Field("Song", chooser("Choose a different song", primary = false), "Your cues stay when you swap songs."),
      number("Beats per minute", "Marks snap to this beat grid.", _.bpm, (s, d) => s.copy(bpm = d), d => d >= 40 && d <= 250),
      number("A beat lands at (seconds)", "Any beat works; it lines the grid up.", _.firstBeat, (s, d) => s.copy(firstBeat = d), d => d >= 0 && d < 10),
      Text.hint("Install this page to your home screen so the phone keeps the song and cues."),
    )

  private def chooser(label: String, primary: Boolean): HtmlElement =
    htmlTag("label")(
      cls := (if primary then "button primary" else "button"),
      label,
      input(
        typ := "file", accept := "audio/*,.mp3,.m4a", cls := "visually-hidden",
        inContext(el => onChange --> { _ =>
          val files = el.ref.files
          if files != null && files.length > 0 then choose(files(0))
          el.ref.value = ""
        }),
      ),
    )

  private def playBar(activeId: Signal[Option[String]]): HtmlElement =
    val eight = () => 8 * setup.now().beat
    div(
      cls := "music-bar",
      child <-- editing.signal.map(e =>
        if e then input(
          typ := "range", aria.label := "Position in the song", minAttr := "0", stepAttr := "0.1",
          maxAttr <-- duration.signal.map(_.toString),
          controlled(value <-- position.signal.map(_.toString), onInput.mapToValue --> (v => v.toDoubleOption.foreach(seek))),
        )
        else div(cls := "music-progress",
          div(cls := "music-progress-fill",
            width <-- position.signal.combineWith(duration.signal).map((p, d) => if d > 0 then s"${100 * p / d}%" else "0%")))
      ),
      div(
        cls := "music-bar-row",
        div(
          cls := "music-now",
          span(cls := "music-time", child.text <-- position.signal.combineWith(duration.signal).map((p, d) =>
            s"${MusicSetup.clock(p)} / ${MusicSetup.clock(d)}")),
          span(cls := "music-cue", child.text <-- activeId.combineWith(setup.signal).map((id, s) =>
            id.flatMap(i => s.cues.find(_.id == i)).fold("")(_.name))),
        ),
        child.maybe <-- editing.signal.map(e => Option.when(e)(
          Button(cls := "small", aria.label := "Back one eight", "−8", onClick --> (_ => seek(audio.currentTime - eight())))
        )),
        button(
          typ := "button", cls := "music-play",
          child.text <-- playing.signal.map(if _ then "Pause" else "Play"),
          onClick --> (_ => toggle()),
        ),
        child.maybe <-- editing.signal.map(e => Option.when(e)(
          Button(cls := "small", aria.label := "Forward one eight", "+8", onClick --> (_ => seek(audio.currentTime + eight())))
        )),
      ),
    )

  // --- browser glue --------------------------------------------------------------------------

  /** Keep the screen on while the music plays, where the browser allows it. */
  private object WakeLock:
    private var lock = Option.empty[js.Dynamic]
    private def api = dom.window.navigator.asInstanceOf[js.Dynamic].wakeLock

    def hold(): Unit =
      if !js.isUndefined(api) && lock.isEmpty && dom.document.visibilityState == "visible" then
        Try(api.request("screen").asInstanceOf[js.Promise[js.Dynamic]].`then`[Unit](l => lock = Some(l))): Unit

    def release(): Unit =
      lock.foreach(l => Try(l.release()))
      lock = None

    // The browser drops the lock when the page is hidden; take it back on return.
    dom.document.addEventListener("visibilitychange", (_: dom.Event) =>
      if dom.document.visibilityState == "visible" then
        lock = None
        if playing.now() then hold()
    )

  /** Lock screen and speaker buttons: play, pause, previous (this cue again), next (the next cue). */
  private object LockScreen:
    private def session = dom.window.navigator.asInstanceOf[js.Dynamic].mediaSession

    def handlers(): Unit = if !js.isUndefined(session) then
      def on(action: String)(f: => Unit): Unit =
        Try(session.setActionHandler(action, ((_: js.Any) => f): js.Function1[js.Any, Unit])): Unit
      on("play")(play())
      on("pause")(audio.pause())
      on("previoustrack")(active.orElse(setup.now().cues.headOption).foreach(jump))
      on("nexttrack")(setup.now().after(active).foreach(jump))

    def title(name: String): Unit =
      if !js.isUndefined(session) && !js.isUndefined(js.Dynamic.global.MediaMetadata) then
        Try(session.metadata = js.Dynamic.newInstance(js.Dynamic.global.MediaMetadata)(js.Dynamic.literal(title = name, artist = "Move the Butte"))): Unit

  /** The one song, kept in IndexedDB so it survives reloads. */
  private object SongStore:
    private val Db = "dance-music"
    private val Store = "songs"
    private val Key = "current"

    private def request[A](r: js.Dynamic): Future[A] =
      val p = Promise[A]()
      r.onsuccess = (_: js.Any) => p.trySuccess(r.result.asInstanceOf[A]): Unit
      r.onerror = (_: js.Any) => p.tryFailure(new Exception(Try(r.error.message.toString).getOrElse("storage error"))): Unit
      p.future

    private lazy val db: Future[js.Dynamic] =
      val idb = dom.window.asInstanceOf[js.Dynamic].indexedDB
      if js.isUndefined(idb) then Future.failed(new Exception("no storage on this browser"))
      else
        val open = idb.open(Db, 1)
        open.onupgradeneeded = (_: js.Any) => open.result.createObjectStore(Store): Unit
        request[js.Dynamic](open)

    private def store(mode: String): Future[js.Dynamic] = db.map(_.transaction(Store, mode).objectStore(Store))

    def save(file: dom.File): Future[Unit] =
      store("readwrite").flatMap(s => request[js.Any](s.put(js.Dynamic.literal(name = file.name, blob = file), Key))).map(_ => ())

    def load(): Future[Option[(String, dom.Blob)]] =
      store("readonly").flatMap(s => request[js.Any](s.get(Key))).map { r =>
        Option(r).filterNot(js.isUndefined).map { v =>
          val d = v.asInstanceOf[js.Dynamic]
          (d.name.asInstanceOf[String], d.blob.asInstanceOf[dom.Blob])
        }
      }

    /** Ask the browser not to clear this site's storage when space runs low. */
    def persist(): Unit =
      val storage = dom.window.navigator.asInstanceOf[js.Dynamic].storage
      if !js.isUndefined(storage) && !js.isUndefined(storage.persist) then Try(storage.persist()): Unit
