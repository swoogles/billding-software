package com.billding.dance

/** A moment in a video, or a part of it to loop (`to`), as a shared link carries it:
  * `/?video=<id>&from=56&to=64#videos`.
  */
final case class Clip(from: Double, to: Option[Double] = None):
  def label: String = to.fold(s"from ${Clip.time(from)}")(t => s"${Clip.time(from)}–${Clip.time(t)}")

object Clip:
  /** The shortest part worth looping, in seconds; and how far a nudge moves an end. */
  val Shortest = 0.5
  val Nudge    = 0.5

  /** 0:56, or 0:56.5 when it isn't a whole second. */
  def time(t: Double): String =
    val d = math.round(math.max(0, t) * 10)
    val s = f"${d / 600}%d:${(d % 600) / 10}%02d"
    if d % 10 == 0 then s else s"$s.${d % 10}"

  private def seconds(t: Double): String =
    val d = math.round(math.max(0, t) * 10)
    if d % 10 == 0 then (d / 10).toString else s"${d / 10}.${d % 10}"

  /** The part of the link after the page's address. */
  def query(video: String, clip: Clip): String =
    s"?video=$video&from=${seconds(clip.from)}" + clip.to.fold("")(t => s"&to=${seconds(t)}") + "#videos"

  /** The video and clip a link names; a loop shorter than `Shortest` is just its start. */
  def parse(param: String => Option[String]): Option[(String, Clip)] =
    for
      id   <- param("video").map(_.trim).filter(_.nonEmpty)
      from  = param("from").flatMap(_.toDoubleOption).filter(t => t >= 0 && !t.isNaN).getOrElse(0.0)
    yield id -> Clip(from, param("to").flatMap(_.toDoubleOption).filter(_ >= from + Shortest))

  /** While looping `from` to `to`: where to jump when the player is at `now`, if anywhere. */
  def loopBack(now: Double, from: Double, to: Double): Option[Double] = Option.when(now >= to)(from)
