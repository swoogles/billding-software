package com.billding.dance

import zio.json.*

/** A key spot in a piece's song, at `at` seconds. */
final case class Cue(id: String, name: String, at: Double) derives JsonCodec

/** A piece's rehearsal cues, which the leaders mark; its song's beat grid (any beat at
  * `firstBeat`, `bpm` beats a minute), measured from the song when it's uploaded, that marks snap
  * to and nudges move along; and the lead-in, in beats, everyone in the piece gets before a cue.
  */
final case class CueSheet(cues: List[Cue] = Nil, bpm: Double = 120.0, firstBeat: Double = 0.0, leadIn: Int = LeadIn.Default)
    derives JsonCodec:
  def beat: Double = 60.0 / bpm

  /** The beat nearest `t`. */
  def snap(t: Double): Double = math.max(0, firstBeat + math.round((t - firstBeat) / beat) * beat)

  def nudge(c: Cue, counts: Int): Cue = c.copy(at = math.max(0, c.at + counts * beat))

  /** Where playback starts for a cue: `leadCounts` beats before it. */
  def startFor(c: Cue, leadCounts: Int): Double = math.max(0, c.at - leadCounts * beat)

  /** The last cue reached at `t`. */
  def current(t: Double): Option[Cue] = cues.filter(_.at <= t + 0.05).maxByOption(_.at)

  /** The cue to highlight: the one just tapped while its lead-in plays, otherwise the last one reached. */
  def active(t: Double, tapped: Option[Cue], leadCounts: Int): Option[Cue] =
    tapped.flatMap(c => cues.find(_.id == c.id))
      .filter(c => t < c.at + 0.05 && t >= startFor(c, leadCounts) - 0.5)
      .orElse(current(t))

  /** The cue after `c`, or the first one when nothing is active. */
  def after(c: Option[Cue]): Option[Cue] = cues.filter(x => c.forall(_.at < x.at)).minByOption(_.at)

  def withCue(c: Cue): CueSheet = copy(cues = (c :: cues.filterNot(_.id == c.id)).sortBy(_.at))
  def without(id: String): CueSheet = copy(cues = cues.filterNot(_.id == id))

object CueSheet:
  val MaxCues = 200
  val MaxName = 60

  /** Before anyone has marked a piece: Uprising's official cut has a measured grid
    * (dance-formations/audio/beats.json); other songs start at a plain 120.
    */
  def defaultFor(piece: String): CueSheet =
    if piece == Butte.Uprising then CueSheet(bpm = 128.0, firstBeat = 0.334) else CueSheet()

  /** Trimmed names (a blank one reads "Cue"), in song order. */
  def clean(s: CueSheet): CueSheet =
    s.copy(cues = s.cues.map(c => c.copy(name = Option(c.name.trim).filter(_.nonEmpty).getOrElse("Cue"))).sortBy(_.at))

  /** Why this sheet can't be saved, if it can't. */
  def problems(s: CueSheet): List[String] =
    List(
      Option.when(!(s.bpm >= 40 && s.bpm <= 250))("beats per minute must be between 40 and 250"),
      Option.when(!(s.firstBeat >= 0 && s.firstBeat < 10))("the first beat must be within the first 10 seconds"),
      Option.when(!LeadIn.Choices.exists(_._1 == s.leadIn))("that lead-in isn't one of the choices"),
      Option.when(s.cues.size > MaxCues)(s"at most $MaxCues cues"),
      Option.when(s.cues.exists(c => !(c.at >= 0 && c.at <= 3600)))("a cue is outside the song"),
      Option.when(s.cues.exists(_.name.length > MaxName))(s"a cue name is at most $MaxName characters"),
      Option.when(s.cues.exists(c => c.id.isEmpty || c.id.length > 64))("a cue has a bad id"),
      Option.when(s.cues.map(_.id).distinct.size != s.cues.size)("two cues share an id"),
    ).flatten

  /** 0:00 style; tenths too when `fine`. */
  def clock(t: Double, fine: Boolean = false): String =
    val s = math.max(0, t)
    val whole = s.toInt
    val base = f"${whole / 60}:${whole % 60}%02d"
    if fine then s"$base.${((s - whole) * 10).toInt}" else base

/** A piece's song as a leader uploaded it: `version` changes with every new upload. */
final case class SongInfo(name: String, version: String, size: Int) derives JsonCodec

object SongInfo:
  /** Under the host's 10 MB request cap: a 4-minute mp3 at 320 kbps is about 9.6 MB. */
  val MaxBytes: Int = 9_800_000
  val Extensions: Set[String] = Set("mp3", "m4a", "aac", "wav", "ogg", "oga", "flac")

  /** Why this upload isn't a song we keep, if it isn't. */
  def problem(name: String, contentType: String, size: Int): Option[String] =
    val ext = name.split('.').lastOption.map(_.toLowerCase).getOrElse("")
    if size == 0 then Some("That file is empty.")
    else if size > MaxBytes then Some("That song is over 9.8 MB. Export it as an mp3 at 192 kbps and try again.")
    else if !contentType.startsWith("audio/") && !Extensions(ext) then Some("That doesn't look like a song. Upload an mp3.")
    else None

/** A piece's cue sheet, its song (if a leader has uploaded one), and whether the person asking may
  * change them.
  */
final case class MusicSheet(piece: String, sheet: CueSheet, canEdit: Boolean, song: Option[SongInfo] = None) derives JsonCodec

/** The lead-in choices, in beats. */
object LeadIn:
  val Default = 8
  val Choices: List[(Int, String)] = List(0 -> "None", 4 -> "Half an eight", 8 -> "One eight", 16 -> "Two eights")
