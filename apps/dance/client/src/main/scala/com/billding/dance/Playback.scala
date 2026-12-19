package com.billding.dance

import org.scalajs.dom
import scala.concurrent.{Future, Promise}
import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.Try

/** A dancer's place on this device. Replacing a clip or moving its start resets the bookmark. */
private[dance] object Playback:
  private val Margin = 5

  def key(v: Video): String = s"dance.playback.${v.id}.${v.youtube}.${v.startSeconds}"

  def resume(v: Video): Option[Int] =
    Try(Option(dom.window.localStorage.getItem(key(v)))).toOption.flatten
      .flatMap(_.toIntOption).filter(_ >= v.startSeconds + Margin)

  def label(seconds: Int): String =
    val hours = if seconds >= 3600 then s"${seconds / 3600}:" else ""
    val minutes = if hours.isEmpty then (seconds / 60).toString else f"${seconds / 60 % 60}%02d"
    f"Resume at $hours$minutes:${seconds % 60}%02d"

  def bookmark(v: Video, seconds: Double, duration: Double): Option[Int] =
    Option.when(seconds >= v.startSeconds + Margin && seconds < duration - Margin)(seconds.toInt)

  // Load YouTube's player API only after Play. The iframe still works if the script is blocked.
  private lazy val api: Future[Unit] =
    val ready = Promise[Unit]()
    val window = dom.window.asInstanceOf[js.Dynamic]
    window.onYouTubeIframeAPIReady = (() => { ready.trySuccess(()); () }): js.Function0[Unit]
    val script = dom.document.createElement("script").asInstanceOf[dom.html.Script]
    script.src = "https://www.youtube.com/iframe_api"
    script.addEventListener("error", (_: dom.Event) => { ready.tryFailure(new Exception("Player API unavailable")); () })
    dom.document.head.appendChild(script)
    ready.future

  /** Attach to an existing player, with the song following it if `song`. Stop observing when the
    * dancer leaves Videos.
    */
  def track(v: Video, frame: dom.Element, song: Option[SongSync] = None): () => Unit =
    var mounted = true
    var player = Option.empty[js.Dynamic]
    var timer = Option.empty[Int]

    def save(at: Option[Int]): Unit = Try {
      at match
        case Some(seconds) => dom.window.localStorage.setItem(key(v), seconds.toString)
        case None          => dom.window.localStorage.removeItem(key(v))
    }: Unit

    def sample(p: js.Dynamic): Unit =
      val duration = p.getDuration().asInstanceOf[Double]
      if duration > 0 then save(bookmark(v, p.getCurrentTime().asInstanceOf[Double], duration))

    def stop(): Unit =
      timer.foreach(dom.window.clearInterval)
      timer = None

    def observe(p: js.Dynamic, state: Int): Unit =
      if mounted then
        song.foreach(_.tick())
        stop()
        state match
          case 1 => timer = Some(dom.window.setInterval(() => sample(p), 2000)) // playing
          case 2 => sample(p) // paused
          case 0 => save(None) // ended
          case _ => ()

    api.foreach { _ =>
      if mounted then
        val yt = dom.window.asInstanceOf[js.Dynamic].YT
        // Autoplay may already have started before the API finished loading.
        val ready: js.Function1[js.Dynamic, Unit] = e =>
          song.foreach(_.attach(e.target))
          observe(e.target, e.target.getPlayerState().asInstanceOf[Int])
        val changed: js.Function1[js.Dynamic, Unit] = e => observe(e.target, e.data.asInstanceOf[Int])
        val options = js.Dynamic.literal(events = js.Dynamic.literal(onReady = ready, onStateChange = changed))
        player = Some(js.Dynamic.newInstance(yt.Player)(frame, options))
    }
    () =>
      mounted = false
      if timer.nonEmpty then player.foreach(sample)
      stop()
      song.foreach(_.stop())
      player.foreach(_.destroy())
