package com.billding.dance

import com.billding.platform.client.{ShareApp, Button, Field, Http, Sheet, SignIn, Text, Undo}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.util.{Failure, Success, Try}

/** Rehearsal music: big cue buttons that jump to a key spot (with a lead-in) and play.
  *
  * Each piece's cues and song are shared (CueSheets): a leader uploads the song and marks the cues,
  * and every dancer who is signed in gets both. The app keeps the song in its own storage on the
  * phone (IndexedDB), fetching it again only when a leader uploads a new cut, so jumps are instant
  * and it plays offline at the studio. Pause/play and previous/next cue also work from the lock
  * screen and speaker buttons.
  */
private[dance] object Music:
  private val PieceKey = "dance.music.piece"
  private val LeadKey  = "dance.music.lead"
  private def sheetKey(piece: String) = s"dance.music.sheet.$piece"

  private enum Song:
    /** Missing: no leader has uploaded one. SignedOut: there is one, but only for people signed in. */
    case Loading, Missing, Fetching, SignedOut
    case Ready(version: String)
    case Failed(message: String)

  private def stored(key: String): Option[String] = Try(Option(dom.window.localStorage.getItem(key))).toOption.flatten
  private def store(key: String, value: String): Unit = Try(dom.window.localStorage.setItem(key, value)): Unit

  /** A shared link names its piece (`/?piece=uprising#music`); otherwise the one used last. */
  val linked: Option[String] =
    Try(Option(new dom.URLSearchParams(dom.window.location.search).get("piece"))).toOption.flatten.filter(id => Butte.piece(id).isDefined)
  linked.foreach(store(PieceKey, _))
  private val piece    = Var(linked.orElse(stored(PieceKey)).filter(id => Butte.piece(id).isDefined).getOrElse(Butte.pieces.head.id))
  private val music    = Var(Option.empty[MusicSheet])
  private val lead     = Var(stored(LeadKey).flatMap(_.toIntOption).getOrElse(LeadIn.Default))
  private val song     = Var(Song.Loading)
  private val position = Var(0.0)
  private val duration = Var(0.0)
  private val playing  = Var(false)
  private val tapped   = Var(Option.empty[Cue])
  private val editing  = Var(false)
  private val problem  = Var(Option.empty[String])
  private val picking  = Var(false)
  private val uploading = Var(false)

  private val sheet: Signal[CueSheet] = music.signal.map(_.fold(CueSheet())(_.sheet))
  private val canEdit: Signal[Boolean] = music.signal.map(_.exists(_.canEdit)).distinct
  private def sheetNow: CueSheet = music.now().fold(CueSheet())(_.sheet)

  // --- the piece's cues ----------------------------------------------------------------------

  /** The phone's copy first (works offline), then the server's. */
  private def loadCues(id: String): Unit =
    music.set(stored(sheetKey(id)).flatMap(_.fromJson[MusicSheet].toOption).map(_.copy(canEdit = false)))
    Http.get[MusicSheet](s"/api/music/$id").foreach {
      case Right(m) if piece.now() == id =>
        music.set(Some(m)); store(sheetKey(id), m.toJson)
        if !m.canEdit then editing.set(false)
        sync(id, m.song)
      case Right(_) => ()
      case Left(e)  =>
        if music.now().isEmpty then problem.set(Some(s"Couldn't load the cues: $e"))
        if song.now() == Song.Loading then song.set(Song.Failed("Couldn't get the song. Check your connection and try again."))
    }

  private var saveTimer = Option.empty[Int]

  /** A leader's change: show it now, keep it on the phone, and save it shortly after the last change. */
  private def change(f: CueSheet => CueSheet): Unit = music.now().filter(_.canEdit).foreach { m =>
    val next = m.copy(sheet = f(m.sheet))
    music.set(Some(next))
    store(sheetKey(next.piece), next.toJson)
    saveTimer.foreach(dom.window.clearTimeout)
    saveTimer = Some(dom.window.setTimeout(() => save(next.piece), 700))
  }

  private def save(id: String): Unit = music.now().filter(_.piece == id).foreach { m =>
    Http.put[MusicSheet](s"/api/music/$id", m.sheet.toJson).foreach {
      case Right(_) => problem.set(None)
      case Left(e)  => problem.set(Some(s"Cues not saved: $e"))
    }
  }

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

  private def use(version: String, blob: dom.Blob): Unit =
    objectUrl.foreach(dom.URL.revokeObjectURL)
    val url = dom.URL.createObjectURL(blob)
    objectUrl = Some(url)
    audio.src = url
    audio.load()
    song.set(Song.Ready(version))
    LockScreen.title(pieceName(piece.now()))

  private def have: Option[String] = song.now() match
    case Song.Ready(v) => Some(v)
    case _             => None

  /** Bring the phone's copy up to the leaders' latest upload. */
  private def sync(id: String, latest: Option[SongInfo]): Unit = latest match
    case None       => if have.isEmpty then song.set(Song.Missing)
    case Some(info) => if !have.contains(info.version) then fetchSong(id, info)

  /** Download the song into the app's own storage. Only works signed in. */
  private def fetchSong(id: String, info: SongInfo): Unit =
    if have.isEmpty then song.set(Song.Fetching)
    dom.fetch(s"/api/music/$id/song").toFuture.flatMap { r =>
      if r.status == 401 then Future.successful(Left(Song.SignedOut))
      else if !r.ok then Future.successful(Left(Song.Failed(s"Couldn't get the song (${r.status}). Try again in a moment.")))
      else r.blob().toFuture.map(Right(_))
    }.onComplete {
      case _ if piece.now() != id => ()
      case Success(Right(blob)) =>
        if !playing.now() then use(info.version, blob)
        SongStore.save(id, info.version, blob).failed.foreach(e =>
          problem.set(Some(s"This phone wouldn't keep the song (${e.getMessage}); it will download again next time.")))
      case Success(Left(state)) => if have.isEmpty then song.set(state)
      case Failure(e)           => if have.isEmpty then song.set(Song.Failed(s"Couldn't get the song: ${e.getMessage}. Check your connection."))
    }

  /** A leader uploads the piece's song; everyone's phone picks it up next time they open the piece. */
  private def upload(file: dom.File): Unit =
    val id = piece.now()
    SongInfo.problem(file.name, file.`type`, file.size.toInt) match
      case Some(p) => problem.set(Some(p))
      case None =>
        uploading.set(true); problem.set(None)
        val init = new dom.RequestInit {}
        init.method = dom.HttpMethod.PUT
        init.body = file
        init.headers = js.Dictionary(
          "X-File-Name" -> js.URIUtils.encodeURIComponent(file.name),
          "Content-Type" -> Option(file.`type`).filter(_.nonEmpty).getOrElse("audio/mpeg"),
        )
        dom.fetch(s"/api/music/$id/song", init).toFuture.flatMap(r =>
          r.text().toFuture.map(body => if r.ok then body.fromJson[SongInfo] else Left(body.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse(s"Something went wrong (${r.status}).")))
        ).onComplete { result =>
          uploading.set(false)
          result match
            case Success(Right(info)) =>
              music.update(_.map(m => if m.piece == id then m.copy(song = Some(info)) else m))
              music.now().filter(_.piece == id).foreach(m => store(sheetKey(id), m.toJson))
              SongStore.save(id, info.version, file)
              if piece.now() == id then use(info.version, file)
            case Success(Left(e)) => problem.set(Some(s"Song not uploaded: $e"))
            case Failure(e)       => problem.set(Some(s"Song not uploaded: ${e.getMessage}"))
        }

  private def shareUrl: String = s"${dom.window.location.origin}/?piece=${piece.now()}#music"

  private def pieceName(id: String): String = Butte.piece(id).fold("Rehearsal music")(_.name)

  private def open(id: String): Unit =
    audio.pause()
    objectUrl.foreach(dom.URL.revokeObjectURL)
    objectUrl = None
    audio.removeAttribute("src")
    position.set(0); duration.set(0); tapped.set(None); problem.set(None)
    song.set(Song.Loading)
    loadCues(id)
    // The phone's copy plays at once; the server's sheet says whether a newer upload is waiting.
    SongStore.load(id).onComplete {
      case Success(Some((version, blob))) if piece.now() == id && have.isEmpty =>
        use(version, blob)
        music.now().filter(_.piece == id).foreach(m => sync(id, m.song))
      case _ => ()
    }

  private def switchTo(id: String): Unit =
    if id != piece.now() then
      piece.set(id)
      store(PieceKey, id)
      editing.set(false)
      open(id)

  /** Set up once, the first time the player opens. */
  private lazy val started: Unit =
    SongStore.persist()
    LockScreen.handlers()
    open(piece.now())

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
    seek(sheetNow.startFor(c, lead.now()))
    play()

  private def jumpTo(id: String): Unit = sheetNow.cues.find(_.id == id).foreach(jump)

  private def active: Option[Cue] = sheetNow.active(audio.currentTime, tapped.now(), lead.now())

  private def mark(): Unit =
    val s = sheetNow
    val id = s"${js.Date.now().toLong}-${(math.random() * 1e6).toInt}"
    change(_.withCue(Cue(id, s"Cue ${s.cues.size + 1}", s.snap(audio.currentTime))))

  private def remove(c: Cue): Unit =
    change(_.without(c.id))
    Undo.offer(s"Removed ${c.name}")(change(_.withCue(c)))

  // --- the page ------------------------------------------------------------------------------

  /** `pieces` are the ones this person can choose between; `close` leaves the player. */
  def view(pieces: Signal[List[Piece]], close: () => Unit): HtmlElement =
    started
    val activeId: Signal[Option[String]] =
      position.signal.combineWith(sheet, tapped.signal, lead.signal).map((t, s, tp, l) => s.active(t, tp, l).map(_.id)).distinct

    div(
      cls := "music",
      // Someone who isn't in the remembered piece starts on one of theirs.
      pieces --> (ps => if ps.nonEmpty && !ps.exists(_.id == piece.now()) then switchTo(ps.head.id)),
      div(
        cls := "music-head",
        Button.quiet("‹ Back", onClick --> (_ => close())),
        // The piece's name; with more than one piece to choose from, it opens the list.
        child <-- pieces.map(_.size > 1).distinct.map(choosing =>
          if choosing then button(
            typ := "button", cls := "music-title music-title-pick", aria.hasPopup := true,
            child.text <-- piece.signal.map(pieceName), span(cls := "music-title-caret", aria.hidden := true, " ▾"),
            onClick --> (_ => picking.set(true)),
          )
          else span(cls := "music-title", child.text <-- piece.signal.map(pieceName))
        ),
        span(cls := "music-head-end",
          // Shares this piece's player, so a leader can send it straight to the group.
          ShareApp.link("Share a link to this music", s"${pieceName(piece.now())} music", shareUrl),
          child <-- canEdit.combineWith(song.signal).map {
            case (true, Song.Ready(_)) =>
              Button.quiet(child.text <-- editing.signal.map(if _ then "Done" else "Edit cues"), onClick --> (_ => editing.update(!_)))
            case _ => emptyNode
          },
        ),
      ),
      Sheet("Which piece?", picking.signal, () => picking.set(false),
        div(cls := "music-piece-list",
          children <-- pieces.map(_.map(p => button(
            typ := "button", cls := s"music-piece piece-${p.id}",
            cls("selected") <-- piece.signal.map(_ == p.id),
            aria.current <-- piece.signal.map(id => if id == p.id then "true" else "false"),
            span(cls := "music-piece-name", p.name),
            span(cls := "hint", p.when),
            onClick --> (_ => { picking.set(false); switchTo(p.id) }),
          ))),
        ),
      ),
      child.maybe <-- problem.signal.map(_.map(m => Text.error(m))),
      child <-- song.signal.map {
        case Song.Loading   => Text.muted("Opening the song…")
        case Song.Fetching  => div(Text.muted("Getting the song… This happens once; after that it plays offline."),
                                 cueList(activeId, playable = false))
        case Song.Missing   => div(cls := "music-empty",
                                 child <-- canEdit.map(edit =>
                                   if edit then div(cls := "music-empty",
                                     Text.hint("Upload this piece's song. Only people signed in to Move the Butte can play it, and it never shows up in their files."),
                                     uploader("Upload the song", primary = true))
                                   else Text.hint("A leader hasn't added this piece's song yet.")),
                                 cueList(activeId, playable = false))
        case Song.SignedOut => div(cls := "music-empty",
                                 Text.hint("Sign in to play the music."),
                                 Button.link(SignIn.href, "Sign in"),
                                 cueList(activeId, playable = false))
        case Song.Failed(m) => div(Text.error(m), Button("Try again", onClick --> (_ => open(piece.now()))))
        case Song.Ready(_)  => div(
                                 child <-- editing.signal.map(if _ then editor else cueList(activeId, playable = true)),
                                 setupPanel,
                                 playBar(activeId),
                               )
      },
    )

  private def cueList(activeId: Signal[Option[String]], playable: Boolean): HtmlElement =
    div(
      cls := "cues",
      child.maybe <-- sheet.combineWith(canEdit).map((s, edit) => Option.when(s.cues.isEmpty)(Text.hint(
        if edit then "No cues yet. Tap Edit cues, play the song, and tap Mark at each key spot."
        else "No cues yet. The leaders will mark the key spots."
      ))),
      children <-- sheet.map(_.cues).split(_.id)((id, _, cue) =>
        button(
          typ := "button",
          cls := "cue",
          cls("active") <-- activeId.map(_.contains(id)),
          disabled := !playable,
          onClick --> (_ => jumpTo(id)),
          span(cls := "cue-name", child.text <-- cue.map(_.name)),
          span(cls := "cue-time", child.text <-- cue.map(c => CueSheet.clock(c.at))),
        )
      ),
    )

  private def editor: HtmlElement =
    def edit(id: String)(f: (CueSheet, Cue) => Cue): Unit =
      change(s => s.cues.find(_.id == id).fold(s)(c => s.withCue(f(s, c))))
    div(
      cls := "cues editing",
      Button.primary(cls := "cue-mark", "Mark here", onClick --> (_ => mark())),
      children <-- sheet.map(_.cues).split(_.id)((id, _, cue) =>
        div(
          cls := "cue-edit",
          // Far from ▶ on the right, so it isn't hit by accident.
          Button.quiet(cls := "cue-remove", aria.label := "Remove cue", "✕", onClick --> (_ => sheetNow.cues.find(_.id == id).foreach(remove))),
          input(
            typ := "text", aria.label := "Cue name", maxLength := CueSheet.MaxName,
            controlled(value <-- cue.map(_.name), onInput.mapToValue --> (v => edit(id)((_, c) => c.copy(name = v)))),
          ),
          Button(cls := "small", aria.label := "One count earlier", "−1", onClick --> (_ => edit(id)(_.nudge(_, -1)))),
          span(cls := "cue-time", child.text <-- cue.map(c => CueSheet.clock(c.at, fine = true))),
          Button(cls := "small", aria.label := "One count later", "+1", onClick --> (_ => edit(id)(_.nudge(_, 1)))),
          Button(cls := "small", aria.label := "Play from this cue", "▶", onClick --> (_ => jumpTo(id))),
        )
      ),
    )

  /** Out of the way: the lead-in, another copy of the song, and (for leaders) the beat grid. */
  private def setupPanel: HtmlElement =
    def number(label: String, hint: String, get: CueSheet => Double, set: (CueSheet, Double) => CueSheet, ok: Double => Boolean) =
      Field(label, input(
        typ := "number", stepAttr := "any", inputMode := "decimal",
        value <-- sheet.map(get(_).toString),
        onChange.mapToValue --> (v => v.toDoubleOption.filter(ok).foreach(d => change(set(_, d)))),
      ), hint)

    htmlTag("details")(
      cls := "music-setup",
      htmlTag("summary")("Setup"),
      Field("Lead-in before a cue", select(
        controlled(
          value <-- lead.signal.map(_.toString),
          onChange.mapToValue --> (v => v.toIntOption.foreach { n => lead.set(n); store(LeadKey, n.toString) }),
        ),
        LeadIn.Choices.map((n, label) => option(value := n.toString, label)),
      ), "Just on this phone."),
      child.maybe <-- canEdit.map(edit => Option.when(edit)(div(
        Field("Song", uploader("Upload a new version", primary = false),
          "Everyone's phone picks it up the next time they open this piece. Check the cues still line up."),
        number("Beats per minute", "Marks snap to this beat grid; lead-ins and nudges count along it.", _.bpm, (s, d) => s.copy(bpm = d), d => d >= 40 && d <= 250),
        number("A beat lands at (seconds)", "Any beat works; it lines the grid up.", _.firstBeat, (s, d) => s.copy(firstBeat = d), d => d >= 0 && d < 10),
        tempoChanges,
      ))),
    )

  /** For a medley: from each change on, the song counts at its own tempo. */
  private def tempoChanges: HtmlElement =
    def set(i: Int)(f: (Tempo, Double) => Tempo, ok: Double => Boolean)(v: String): Unit =
      v.toDoubleOption.filter(ok).foreach(d => change(s => s.copy(tempos = s.tempos.updated(i, f(s.tempos(i), d)).sortBy(_.from))))
    def box(label: String, get: Tempo => Double, tempo: Signal[Tempo], onSet: String => Unit) =
      htmlTag("label")(cls := "tempo-field", span(cls := "hint", label), input(
        typ := "number", stepAttr := "any", inputMode := "decimal",
        value <-- tempo.map(get(_).toString), onChange.mapToValue --> onSet,
      ))
    div(
      cls := "tempo-changes",
      h4("Tempo changes"),
      Text.hint("For a medley: from each change on, counts follow its tempo."),
      children <-- sheet.map(_.tempos.indices.toList).split(identity)((i, _, _) =>
        val tempo = sheet.map(_.tempos.lift(i)).changes.collect { case Some(t) => t }.toSignal(sheetNow.tempos(i))
        div(
          cls := "tempo-row",
          Button.quiet(cls := "cue-remove", aria.label := "Remove tempo change", "✕",
            onClick --> (_ => change(s => s.copy(tempos = s.tempos.patch(i, Nil, 1))))),
          box("From (s)", _.from, tempo, set(i)((t, d) => t.copy(from = d), d => d > 0 && d <= 3600)),
          box("BPM", _.bpm, tempo, set(i)((t, d) => t.copy(bpm = d), d => d >= 40 && d <= 250)),
          box("A beat at (s)", _.beatAt, tempo, set(i)((t, d) => t.copy(beatAt = d), d => d >= 0 && d <= 3600)),
        )
      ),
      Button("Tempo changes here", onClick --> { _ =>
        val t = math.max(0.1, math.round(audio.currentTime * 10) / 10.0)
        change(s => s.withTempo(Tempo(t, s.tempoAt(t).bpm, t)))
      }),
    )

  /** For leaders: pick the song file and upload it. */
  private def uploader(label: String, primary: Boolean): HtmlElement =
    htmlTag("label")(
      cls := (if primary then "button primary" else "button"),
      cls("disabled") <-- uploading.signal,
      child.text <-- uploading.signal.map(if _ then "Uploading…" else label),
      input(
        typ := "file", accept := "audio/*,.mp3,.m4a", cls := "visually-hidden",
        disabled <-- uploading.signal,
        inContext(el => onChange --> { _ =>
          val files = el.ref.files
          if files != null && files.length > 0 then upload(files(0))
          el.ref.value = ""
        }),
      ),
    )

  private def playBar(activeId: Signal[Option[String]]): HtmlElement =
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
            s"${CueSheet.clock(p)} / ${CueSheet.clock(d)}")),
          span(cls := "music-cue", child.text <-- activeId.combineWith(sheet).map((id, s) =>
            id.flatMap(i => s.cues.find(_.id == i)).fold("")(_.name))),
        ),
        child.maybe <-- editing.signal.map(e => Option.when(e)(
          Button(cls := "small", aria.label := "Back one eight", "−8", onClick --> (_ => seek(sheetNow.countFrom(audio.currentTime, -8))))
        )),
        button(
          typ := "button", cls := "music-play",
          child.text <-- playing.signal.map(if _ then "Pause" else "Play"),
          onClick --> (_ => toggle()),
        ),
        child.maybe <-- editing.signal.map(e => Option.when(e)(
          Button(cls := "small", aria.label := "Forward one eight", "+8", onClick --> (_ => seek(sheetNow.countFrom(audio.currentTime, 8))))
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
      on("previoustrack")(active.orElse(sheetNow.cues.headOption).foreach(jump))
      on("nexttrack")(sheetNow.after(active).foreach(jump))

    def title(name: String): Unit =
      if !js.isUndefined(session) && !js.isUndefined(js.Dynamic.global.MediaMetadata) then
        Try(session.metadata = js.Dynamic.newInstance(js.Dynamic.global.MediaMetadata)(js.Dynamic.literal(title = name, artist = "Move the Butte"))): Unit

  /** One song per piece, kept in IndexedDB so it survives reloads. */
  private object SongStore:
    private val Db = "dance-music"
    private val Store = "songs"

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

    def save(piece: String, version: String, blob: dom.Blob): Future[Unit] =
      store("readwrite").flatMap(s => request[js.Any](s.put(js.Dynamic.literal(version = version, blob = blob), piece))).map(_ => ())

    /** The version and the song. Songs a dancer chose themselves, before leaders uploaded them,
      * have no version and are ignored.
      */
    def load(piece: String): Future[Option[(String, dom.Blob)]] =
      store("readonly").flatMap(s => request[js.Any](s.get(piece))).map { r =>
        Option(r).filterNot(js.isUndefined).map(_.asInstanceOf[js.Dynamic]).filterNot(d => js.isUndefined(d.version)).map { d =>
          (d.version.asInstanceOf[String], d.blob.asInstanceOf[dom.Blob])
        }
      }

    /** Ask the browser not to clear this site's storage when space runs low. */
    def persist(): Unit =
      val storage = dom.window.navigator.asInstanceOf[js.Dynamic].storage
      if !js.isUndefined(storage) && !js.isUndefined(storage.persist) then Try(storage.persist()): Unit
