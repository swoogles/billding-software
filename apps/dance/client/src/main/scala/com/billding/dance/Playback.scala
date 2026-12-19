package com.billding.dance

import org.scalajs.dom
import scala.util.Try

/** A dancer's place in each video, on this device. A remade video starts over. */
private[dance] object Playback:
  private val Margin = 5

  def key(v: Video): String = s"dance.playback.${v.id}.${v.version}"

  def resume(v: Video): Option[Int] =
    Try(Option(dom.window.localStorage.getItem(key(v)))).toOption.flatten.flatMap(_.toIntOption).filter(_ >= Margin)

  def label(seconds: Int): String =
    val hours = if seconds >= 3600 then s"${seconds / 3600}:" else ""
    val minutes = if hours.isEmpty then (seconds / 60).toString else f"${seconds / 60 % 60}%02d"
    f"Resume at $hours$minutes:${seconds % 60}%02d"

  def bookmark(seconds: Double, duration: Double): Option[Int] =
    Option.when(seconds >= Margin && seconds < duration - Margin)(seconds.toInt)

  /** Keep the place as it plays; forget it at the end. */
  def track(v: Video, player: dom.html.Video): Unit =
    var saved = 0.0
    def save(at: Option[Int]): Unit = Try {
      at match
        case Some(s) => dom.window.localStorage.setItem(key(v), s.toString)
        case None    => dom.window.localStorage.removeItem(key(v))
    }: Unit
    def sample(): Unit = if player.duration > 0 then save(bookmark(player.currentTime, player.duration))
    player.addEventListener("timeupdate", (_: dom.Event) =>
      if math.abs(player.currentTime - saved) >= 2 then { saved = player.currentTime; sample() })
    player.addEventListener("pause", (_: dom.Event) => sample())
    player.addEventListener("ended", (_: dom.Event) => save(None))
