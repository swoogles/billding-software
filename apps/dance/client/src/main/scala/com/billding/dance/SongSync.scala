package com.billding.dance

import com.billding.platform.client.Http
import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.util.{Success, Try}

/** Decodes audio (a song, or a video's sound track) in the browser, down to mono at 8 kHz:
  * plenty for finding beats and lining recordings up.
  */
private[dance] object AudioFile:
  val Rate = 8000

  def mono(blob: dom.Blob): Future[(Array[Float], Int)] =
    val ctx = js.Dynamic.newInstance(js.Dynamic.global.OfflineAudioContext)(1, 1, Rate)
    for
      bytes   <- blob.asInstanceOf[js.Dynamic].arrayBuffer().asInstanceOf[js.Promise[js.Any]].toFuture
      decoded <- ctx.decodeAudioData(bytes).asInstanceOf[js.Promise[js.Dynamic]].toFuture
    yield
      val channels = decoded.numberOfChannels.asInstanceOf[Int]
      val length   = decoded.length.asInstanceOf[Int]
      val out      = new Array[Float](length)
      (0 until channels).foreach { c =>
        val data = decoded.getChannelData(c).asInstanceOf[js.typedarray.Float32Array]
        var i = 0
        while i < length do { out(i) += data(i) / channels; i += 1 }
      }
      (out, decoded.sampleRate.asInstanceOf[Double].toInt)

/** Each piece's song as this phone has it (the Music player's copy in IndexedDB), brought up to the
  * leaders' latest upload when online. Asked for once per piece per visit.
  */
private[dance] object SongFiles:
  private var asked  = Map.empty[String, Future[Option[dom.Blob]]]
  private var loaded = Map.empty[String, dom.Blob]

  /** Already here: lets a tap start the song straight away (phones only allow that inside the tap). */
  def now(piece: String): Option[dom.Blob] = loaded.get(piece)

  def blob(piece: String): Future[Option[dom.Blob]] =
    asked.getOrElse(piece, {
      val f = load(piece)
      asked += piece -> f
      f.onComplete {
        case Success(Some(b)) => loaded += piece -> b
        case _                => asked -= piece // try again next time
      }
      f
    })

  private def load(piece: String): Future[Option[dom.Blob]] =
    Music.SongStore.load(piece).recover(_ => None).flatMap { have =>
      Http.get[MusicSheet](s"/api/music/$piece").flatMap {
        case Right(sheet) => sheet.song match
          case Some(info) if !have.exists(_._1 == info.version) => fetch(piece, info).map(_.orElse(have.map(_._2)))
          case _                                                => Future.successful(have.map(_._2))
        case Left(_) => Future.successful(have.map(_._2)) // offline: the phone's copy
      }.recover(_ => have.map(_._2))
    }

  private def fetch(piece: String, info: SongInfo): Future[Option[dom.Blob]] =
    dom.fetch(s"/api/music/$piece/song").toFuture.flatMap { r =>
      if !r.ok then Future.successful(None)
      else r.blob().toFuture.map { b =>
        Music.SongStore.save(piece, info.version, b)
        Some(b)
      }
    }

/** A leader lines a video up with the piece's song from the original recording (with its music).
  * The recording stays on their device: only the offset is saved.
  */
private[dance] object Lineup:
  def find(recording: dom.File, piece: String): Future[Either[String, AudioSync.Match]] =
    SongFiles.blob(piece).flatMap {
      case None => Future.successful(Left("This piece has no song yet. Upload it under Practice → Music first."))
      case Some(song) =>
        (for
          (r, rate) <- AudioFile.mono(recording)
          (s, _)    <- AudioFile.mono(song)
        yield AudioSync.find(r, s, rate).toRight("Couldn't hear the song in that recording. Set where it lines up by hand."))
          .recover(_ => Left("This browser couldn't read that file's sound. Try the video file straight from the phone that recorded it."))
    }

  /** How a match reads to a leader. */
  def describe(offset: Double): String =
    if offset >= 0 then s"The video starts ${clock(offset)} into the song."
    else s"The song starts ${clock(-offset)} into the video."

  def clock(seconds: Double): String =
    val cs = math.round(seconds * 100)
    f"${cs / 6000}:${cs / 100 % 60}%02d.${cs % 100}%02d"

/** Plays the piece's song from the phone in step with a muted YouTube player: it follows play,
  * pause, seeking, buffering and slow motion, and corrects itself if it drifts. With no song on the
  * phone, the video's own sound comes back on.
  */
private[dance] final class SongSync(piece: String, offset: Double):
  private val audio = dom.document.createElement("audio").asInstanceOf[dom.html.Audio]
  audio.preload = "auto"
  private var url     = Option.empty[String]
  private var player  = Option.empty[js.Dynamic]
  private var timer   = Option.empty[Int]
  private var stopped = false
  private var state   = -1
  /** The video time YouTube last reported, and when (YouTube's clock moves in steps). */
  private var seen    = (Double.NaN, 0.0)
  private var settled = 0.0
  /** When YouTube's clock last moved: "playing" with a clock that stands still is a stalled video. */
  private var moved   = 0.0

  private def use(blob: dom.Blob): Unit =
    if url.isEmpty && !stopped then
      val u = dom.URL.createObjectURL(blob)
      url = Some(u)
      audio.src = u

  /** Older browsers return nothing from play(). */
  private def started(): Future[Unit] =
    audio.play().toOption.fold(Future.unit)(_.toFuture)

  SongFiles.now(piece).foreach(use)
  private val ready: Future[Boolean] = SongFiles.blob(piece).map(_.map(use).isDefined).recover(_ => false)

  /** Call inside the tap that starts the video: phones only let a page start sound from a tap, and
    * once this element has played it may play again later.
    */
  def unlock(): Unit = if url.nonEmpty then
    Try {
      audio.muted = true
      started().onComplete { _ =>
        if state != 1 then audio.pause()
        audio.muted = false
      }
    }: Unit

  def attach(p: js.Dynamic): Unit =
    player = Some(p)
    ready.foreach(ok => if !ok && !stopped then Try(p.unMute()))
    timer = Some(dom.window.setInterval(() => tick(), 150))
    tick()

  def tick(): Unit = if !stopped then player.foreach { p =>
    Try {
      val now   = dom.window.performance.now()
      val st    = p.getPlayerState().asInstanceOf[Int]
      val t     = p.getCurrentTime().asInstanceOf[Double]
      val rate  = p.getPlaybackRate().asInstanceOf[Double]
      val fresh = t != seen._1 || st != state
      if fresh then seen = (t, now)
      if fresh || st != 1 then moved = now
      state = st
      val stalled = now - moved > 700
      if st == 1 && !stalled && url.nonEmpty then
        val want = seen._1 + (now - seen._2) / 1000 * rate + offset
        if audio.playbackRate != rate then audio.playbackRate = rate
        val songLength = audio.duration
        if want < 0 || (!songLength.isNaN && want >= songLength) then
          if !audio.paused then audio.pause() // before the song comes in, or after it ends
        else if audio.paused then
          audio.currentTime = want
          started().failed.foreach(_ => Try(p.unMute())) // the phone refused: the video's own sound
          settled = now + 1000
        else if fresh && now > settled && math.abs(audio.currentTime - want) > 0.12 then
          audio.currentTime = want
          settled = now + 1000
      else if !audio.paused then audio.pause()
    }: Unit
  }

  def stop(): Unit =
    stopped = true
    timer.foreach(dom.window.clearInterval)
    timer = None
    audio.pause()
    url.foreach(dom.URL.revokeObjectURL)
    url = None
