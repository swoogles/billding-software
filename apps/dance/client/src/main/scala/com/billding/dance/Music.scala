package com.billding.dance

import com.billding.platform.text.*
import com.billding.platform.client.Storage

import com.billding.platform.client.{Button, Field, Http, KeptFiles, FileButton, Later, MediaKeys, Menu, NewId, Progress, Router, ShareApp, SignIn, Text, Undo, WakeLock}
import com.jamesward.tailwind4s.tw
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
  private def sheetKey(piece: String) = s"dance.music.sheet.$piece"

  private enum Song:
    /** Missing: no leader has uploaded one. SignedOut: there is one, but only for people signed in. */
    case Loading, Missing, Fetching, SignedOut
    case Ready(version: String)
    case Failed(message: String)

  private def stored(key: String): Option[String] = Storage.get(key)
  private def store(key: String, value: String): Unit = Storage.set(key, value): Unit

  /** A shared link names its piece (`/?piece=uprising#music`); otherwise the one used last. */
  val linked: Option[String] =
    Try(Option(new dom.URLSearchParams(dom.window.location.search).get("piece"))).toOption.flatten.filter(id => Butte.piece(id).isDefined)
  linked.foreach(store(PieceKey, _))
  private val piece    = Var(linked.orElse(stored(PieceKey)).filter(id => Butte.piece(id).isDefined).getOrElse(Butte.pieces.head.id))
  private val music    = Var(Option.empty[MusicSheet])
  private val song     = Var(Song.Loading)
  private val position = Var(0.0)
  private val duration = Var(0.0)
  private val playing  = Var(false)
  private val tapped   = Var(Option.empty[Cue])
  private val editing  = Var(false)
  private val problem  = Var(Option.empty[String])
  private val picking  = Var(false)
  private val uploading = Var(false)
  private val measuring = Var(false)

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

  private val saving = Later(700)

  /** A leader's change: show it now, keep it on the phone, and save it shortly after the last change. */
  private def change(f: CueSheet => CueSheet): Unit = music.now().filter(_.canEdit).foreach { m =>
    val next = m.copy(sheet = f(m.sheet))
    music.set(Some(next))
    store(sheetKey(next.piece), next.toJson)
    saving(save(next.piece))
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
    on("play") { playing.set(true); screenOn.want(true) }
    on("pause") { playing.set(false); screenOn.want(false) }
    on("ended") { playing.set(false); screenOn.want(false) }
    a

  /** The screen stays on while the music plays, where the browser allows it. */
  private lazy val screenOn = WakeLock.Holder()

  /** One song per piece, kept on the phone. Songs a dancer chose themselves, before leaders
    * uploaded them, have no version and are ignored.
    */
  private val songs = KeptFiles("dance-music", "songs")

  private var objectUrl = Option.empty[String]

  private def use(version: String, blob: dom.Blob): Unit =
    objectUrl.foreach(dom.URL.revokeObjectURL)
    val url = dom.URL.createObjectURL(blob)
    objectUrl = Some(url)
    audio.src = url
    audio.load()
    song.set(Song.Ready(version))
    MediaKeys.title(pieceName(piece.now()), "Move the Butte")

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
        songs.save(id, info.version, blob).failed.foreach(e =>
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
          "X-File-Name" -> Router.encode(file.name),
          "Content-Type" -> Option(file.`type`).filter(_.nonEmpty).getOrElse("audio/mpeg"),
        )
        dom.fetch(s"/api/music/$id/song", init).toFuture.flatMap(r =>
          r.text().toFuture.map(body => if r.ok then Http.read[SongInfo](body) else Left(body.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse(s"Something went wrong (${r.status}).")))
        ).onComplete { result =>
          uploading.set(false)
          result match
            case Success(Right(info)) =>
              music.update(_.map(m => if m.piece == id then m.copy(song = Some(info)) else m))
              music.now().filter(_.piece == id).foreach(m => store(sheetKey(id), m.toJson))
              songs.save(id, info.version, file)
              measure(id, file)
              if piece.now() == id then use(info.version, file)
            case Success(Left(e)) => problem.set(Some(s"Song not uploaded: $e"))
            case Failure(e)       => problem.set(Some(s"Song not uploaded: ${e.getMessage}"))
        }

  /** The song's tempo and beats, measured on this phone (it already has the file) for everyone. */
  private def measure(id: String, file: dom.File): Unit =
    measuring.set(true)
    TempoFinder.grid(file).onComplete { result =>
      measuring.set(false)
      result match
        case Success(Some(g)) if piece.now() == id => change(_.copy(bpm = g.bpm, firstBeat = g.firstBeat))
        case Success(_)                            => ()
        case Failure(e) => problem.set(Some(s"Couldn't measure the song's tempo: ${e.getMessage}"))
    }

  private def shareUrl: String = s"${dom.window.location.origin}/?piece=${piece.now()}#music"

  private def pieceName(id: String): String = Butte.piece(id).fold("Rehearsal music")(_.name)

  private def open(id: String): Unit =
    saving.flush() // the last piece's cues, while they're still here
    audio.pause()
    objectUrl.foreach(dom.URL.revokeObjectURL)
    objectUrl = None
    audio.removeAttribute("src")
    position.set(0); duration.set(0); tapped.set(None); problem.set(None)
    song.set(Song.Loading)
    loadCues(id)
    // The phone's copy plays at once; the server's sheet says whether a newer upload is waiting.
    songs.load(id).onComplete {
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
    KeptFiles.persist()
    screenOn.start()
    // Lock screen and speaker buttons: previous is this cue again, next is the next cue.
    MediaKeys.on("play")(play())
    MediaKeys.on("pause")(audio.pause())
    MediaKeys.on("previoustrack")(active.orElse(sheetNow.cues.headOption).foreach(jump))
    MediaKeys.on("nexttrack")(sheetNow.after(active).foreach(jump))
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
    seek(sheetNow.startFor(c, sheetNow.leadIn))
    play()

  private def jumpTo(id: String): Unit = sheetNow.cues.find(_.id == id).foreach(jump)

  private def active: Option[Cue] = sheetNow.active(audio.currentTime, tapped.now(), sheetNow.leadIn)

  private def mark(): Unit =
    val s = sheetNow
    change(_.withCue(Cue(NewId(), s"Cue ${s.cues.size + 1}", s.snap(audio.currentTime))))

  private def remove(c: Cue): Unit =
    change(_.without(c.id))
    Undo.offer(s"Removed ${c.name}")(change(_.withCue(c)))

  // --- the page ------------------------------------------------------------------------------

  /** `pieces` are the ones this person can choose between; `close` leaves the player. */
  def view(pieces: Signal[List[Piece]], close: () => Unit): HtmlElement =
    started
    val activeId: Signal[Option[String]] =
      position.signal.combineWith(sheet, tapped.signal).map((t, s, tp) => s.active(t, tp, s.leadIn).map(_.id)).distinct

    div(
      cls := tw"pb-40", // clear of the play bar
      // Someone who isn't in the remembered piece starts on one of theirs.
      pieces --> (ps => if ps.nonEmpty && !ps.exists(_.id == piece.now()) then switchTo(ps.head.id)),
      div(
        cls := "music-head", cls := tw"mb-3 flex items-center gap-2",
        Button.quiet("‹ Back", onClick --> (_ => close())),
        // The piece's name; with more than one piece to choose from, it opens the list.
        child <-- pieces.map(_.size > 1).distinct.map(choosing =>
          if choosing then Button.quiet(
            cls := "music-title-pick", cls := tw"min-h-11 min-w-0 flex-1 truncate text-base! font-bold! text-(--fg)! no-underline!", aria.hasPopup := true,
            child.text <-- piece.signal.map(pieceName), span(aria.hidden := true, " ▾"),
            onClick --> (_ => picking.set(true)),
          )
          else span(cls := tw"min-w-0 flex-1 truncate text-center font-bold", child.text <-- piece.signal.map(pieceName))
        ),
        span(cls := tw"flex min-w-16 items-center justify-end gap-1",
          // Shares this piece's player, so a leader can send it straight to the group.
          ShareApp.link("Share a link to this music", s"${pieceName(piece.now())} music", shareUrl),
          child <-- canEdit.combineWith(song.signal).map {
            case (true, Song.Ready(_)) =>
              Button.quiet(child.text <-- editing.signal.map(if _ then "Done" else "Edit cues"), onClick --> (_ => editing.update(!_)))
            case _ => emptyNode
          },
        ),
      ),
      Menu("Which piece?", picking, pieces.combineWith(piece.signal).map((ps, on) =>
        ps.map(p => Menu.Item(if p.id == on then "✓" else "", p.name, () => switchTo(p.id), p.when)))),
      child.maybe <-- problem.signal.map(_.map(m => Text.error(m))),
      child <-- song.signal.map {
        case Song.Loading   => Text.muted("Opening the song…")
        case Song.Fetching  => div(Text.muted("Getting the song… This happens once; after that it plays offline."),
                                 cueList(activeId, playable = false))
        case Song.Missing   => div(cls := tw"grid gap-3",
                                 child <-- canEdit.map(edit =>
                                   if edit then div(cls := tw"grid justify-items-start gap-3",
                                     Text.hint("Upload this piece's song. Only people signed in to Move the Butte can play it, and it never shows up in their files."),
                                     uploader("Upload the song", primary = true))
                                   else Text.hint("A leader hasn't added this piece's song yet.")),
                                 cueList(activeId, playable = false))
        case Song.SignedOut => div(cls := tw"grid gap-3",
                                 Text.hint("Sign in to play the music."),
                                 Button.link(SignIn.href, "Sign in"),
                                 cueList(activeId, playable = false))
        case Song.Failed(m) => div(Text.error(m), Button("Try again", onClick --> (_ => open(piece.now()))))
        case Song.Ready(_)  => div(
                                 child <-- piece.signal.distinct.map(id => StageMap.view(id, () => Some(audio.currentTime),
                                   Some(FormationEditor.Sound(() => audio.pause(), t => { seek(t); play() },
                                     () => Option.when(!audio.paused)(audio.currentTime))))),
                                 child <-- editing.signal.map(if _ then editor else cueList(activeId, playable = true)),
                                 playBar(activeId),
                               )
      },
    )

  private def cueList(activeId: Signal[Option[String]], playable: Boolean): HtmlElement =
    div(
      cls := tw"grid gap-2",
      child.maybe <-- sheet.combineWith(canEdit).map((s, edit) => Option.when(s.cues.isEmpty)(Text.hint(
        if edit then "No cues yet. Tap Edit cues, play the song, and tap Mark at each key spot."
        else "No cues yet. The leaders will mark the key spots."
      ))),
      children <-- sheet.map(_.cues).split(_.id)((id, _, cue) =>
        button(
          typ := "button",
          cls := "card cue", cls := tw"mb-0! flex! min-h-17 items-center justify-between gap-4",
          cls("on") <-- activeId.map(_.contains(id)),
          cls(tw"border-(--accent)!") <-- activeId.map(_.contains(id)),
          disabled := !playable,
          onClick --> (_ => jumpTo(id)),
          span(cls := tw"text-xl font-bold", child.text <-- cue.map(_.name)),
          span(cls := "muted", cls := tw"font-semibold tabular-nums", child.text <-- cue.map(c => MinSec.format(c.at))),
        )
      ),
    )

  private def editor: HtmlElement =
    def edit(id: String)(f: (CueSheet, Cue) => Cue): Unit =
      change(s => s.cues.find(_.id == id).fold(s)(c => s.withCue(f(s, c))))
    div(
      cls := tw"grid gap-2",
      Button.primary(cls := "cue-mark", cls := tw"min-h-14! w-full text-lg!", "Mark here", onClick --> (_ => mark())),
      children <-- sheet.map(_.cues).split(_.id)((id, _, cue) =>
        div(
          cls := tw"flex items-center gap-1",
          // Far from ▶ on the right, so it isn't hit by accident.
          Button.quiet(cls := tw"min-h-11 px-2", aria.label := "Remove cue", "✕", onClick --> (_ => sheetNow.cues.find(_.id == id).foreach(remove))),
          input(
            typ := "text", cls := tw"min-w-0 flex-1", aria.label := "Cue name", maxLength := CueSheet.MaxName,
            controlled(value <-- cue.map(_.name), onInput.mapToValue --> (v => edit(id)((_, c) => c.copy(name = v)))),
          ),
          Button(cls := "small", aria.label := "One count earlier", "−1", onClick --> (_ => edit(id)(_.nudge(_, -1)))),
          span(cls := "muted", cls := tw"font-semibold tabular-nums", child.text <-- cue.map(c => MinSec.tenths(c.at))),
          Button(cls := "small", aria.label := "One count later", "+1", onClick --> (_ => edit(id)(_.nudge(_, 1)))),
          Button(cls := "small", aria.label := "Play from this cue", "▶", onClick --> (_ => jumpTo(id))),
        )
      ),
      div(
        cls := tw"mt-6 border-0 border-t border-(--line)",
        Field("Lead-in before a cue", select(
          controlled(
            value <-- sheet.map(_.leadIn.toString),
            onChange.mapToValue --> (v => v.toIntOption.foreach(n => change(_.copy(leadIn = n)))),
          ),
          LeadIn.Choices.map((n, label) => option(value := n.toString, label)),
        ), "Everyone in the piece gets this lead-in."),
        Field("Song", uploader("Upload a new version", primary = false),
          "Everyone's phone picks it up the next time they open this piece."),
        Text.hint(child.text <-- measuring.signal.combineWith(sheet).map((m, s) =>
          if m then "Measuring the song's tempo…" else f"Tempo: ${s.bpm}%.0f BPM, measured from the song.")),
      ),
    )

  /** For leaders: pick the song file and upload it. */
  private def uploader(label: String, primary: Boolean): HtmlElement =
    FileButton(child.text <-- uploading.signal.map(if _ then "Uploading…" else label), "audio/*,.mp3,.m4a", uploading.signal,
      mods = cls("primary") := primary)(_.headOption.foreach(upload))

  private def playBar(activeId: Signal[Option[String]]): HtmlElement =
    val eight = () => 8 * sheetNow.beat
    div(
      // Just above the bottom tabs, clear of their raised + button.
      cls := tw"fixed inset-x-0 bottom-[calc(4.1rem+var(--safe-bottom))] z-20 border-0 border-t border-(--line) bg-(--surface) px-4 pt-2 pb-6",
      child <-- editing.signal.map(e =>
        if e then input(
          typ := "range", cls := tw"mx-auto mb-2 block w-full max-w-136 accent-(--accent)", aria.label := "Position in the song", minAttr := "0", stepAttr := "0.1",
          maxAttr <-- duration.signal.map(_.toString),
          controlled(value <-- position.signal.map(_.toString), onInput.mapToValue --> (v => v.toDoubleOption.foreach(seek))),
        )
        else Progress(position.signal.combineWith(duration.signal).map((p, d) => if d > 0 then p / d else 0), "How far through the song")
          .amend(cls := tw"mx-auto mb-2 max-w-136")
      ),
      div(
        cls := tw"mx-auto flex max-w-136 items-center gap-2",
        div(
          cls := tw"grid max-w-2/5 min-w-22",
          span(cls := "hint", cls := tw"tabular-nums", child.text <-- position.signal.combineWith(duration.signal).map((p, d) =>
            s"${MinSec.format(p)} / ${MinSec.format(d)}")),
          span(cls := tw"truncate font-bold", child.text <-- activeId.combineWith(sheet).map((id, s) =>
            id.flatMap(i => s.cues.find(_.id == i)).fold("")(_.name))),
        ),
        child.maybe <-- editing.signal.map(e => Option.when(e)(
          Button(cls := "small", aria.label := "Back one eight", "−8", onClick --> (_ => seek(audio.currentTime - eight())))
        )),
        Button.primary(
          cls := "music-play", cls := tw"min-h-14! flex-1 text-xl!",
          child.text <-- playing.signal.map(if _ then "Pause" else "Play"),
          onClick --> (_ => toggle()),
        ),
        child.maybe <-- editing.signal.map(e => Option.when(e)(
          Button(cls := "small", aria.label := "Forward one eight", "+8", onClick --> (_ => seek(audio.currentTime + eight())))
        )),
      ),
    )

/** Decodes a song in the browser (down to mono at 8 kHz, plenty for finding beats) and measures it. */
private object TempoFinder:
  private val Rate = 8000

  def grid(file: dom.File): Future[Option[Beats.Grid]] =
    val ctx = js.Dynamic.newInstance(js.Dynamic.global.OfflineAudioContext)(1, 1, Rate)
    for
      bytes   <- file.asInstanceOf[js.Dynamic].arrayBuffer().asInstanceOf[js.Promise[js.Any]].toFuture
      decoded <- ctx.decodeAudioData(bytes).asInstanceOf[js.Promise[js.Dynamic]].toFuture
    yield
      val channels = decoded.numberOfChannels.asInstanceOf[Int]
      val length   = decoded.length.asInstanceOf[Int]
      val mono     = new Array[Float](length)
      (0 until channels).foreach { c =>
        val data = decoded.getChannelData(c).asInstanceOf[js.typedarray.Float32Array]
        var i = 0
        while i < length do { mono(i) += data(i) / channels; i += 1 }
      }
      Beats.find(mono, decoded.sampleRate.asInstanceOf[Double].toInt)
