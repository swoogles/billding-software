package com.billding.dance

import zio.json.*

/** A key spot in the song, at `at` seconds. */
final case class Cue(id: String, name: String, at: Double) derives JsonCodec

/** Rehearsal music on this phone: the cues, how far before a cue to start, and the song's beat grid
  * (any beat at `firstBeat`, `bpm` beats a minute), which marks snap to and nudges move along.
  * The defaults are Uprising's official cut (dance-formations/audio/beats.json).
  */
final case class MusicSetup(cues: List[Cue] = Nil, leadCounts: Int = 8, bpm: Double = 128.0, firstBeat: Double = 0.334)
    derives JsonCodec:
  def beat: Double = 60.0 / bpm

  /** The beat nearest `t`. */
  def snap(t: Double): Double = math.max(0, firstBeat + math.round((t - firstBeat) / beat) * beat)

  def nudge(c: Cue, counts: Int): Cue = c.copy(at = math.max(0, c.at + counts * beat))

  /** Where playback starts for a cue: the lead-in before it. */
  def startFor(c: Cue): Double = math.max(0, c.at - leadCounts * beat)

  /** The last cue reached at `t`. */
  def current(t: Double): Option[Cue] = cues.filter(_.at <= t + 0.05).maxByOption(_.at)

  /** The cue to highlight: the one just tapped while its lead-in plays, otherwise the last one reached. */
  def active(t: Double, tapped: Option[Cue]): Option[Cue] =
    tapped.flatMap(c => cues.find(_.id == c.id)).filter(c => t < c.at + 0.05 && t >= startFor(c) - 0.5).orElse(current(t))

  /** The cue after `c`, or the first one when nothing is active. */
  def after(c: Option[Cue]): Option[Cue] = cues.filter(x => c.forall(_.at < x.at)).minByOption(_.at)

  def withCue(c: Cue): MusicSetup = copy(cues = (c :: cues.filterNot(_.id == c.id)).sortBy(_.at))
  def without(id: String): MusicSetup = copy(cues = cues.filterNot(_.id == id))

object MusicSetup:
  val LeadChoices: List[(Int, String)] = List(0 -> "None", 4 -> "Half an eight", 8 -> "One eight", 16 -> "Two eights")

  /** 0:00 style; tenths too when `fine`. */
  def clock(t: Double, fine: Boolean = false): String =
    val s = math.max(0, t)
    val whole = s.toInt
    val base = f"${whole / 60}:${whole % 60}%02d"
    if fine then s"$base.${((s - whole) * 10).toInt}" else base
