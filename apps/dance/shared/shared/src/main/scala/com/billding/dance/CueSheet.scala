package com.billding.dance

import zio.json.*

/** A key spot in a piece's song, at `at` seconds. */
final case class Cue(id: String, name: String, at: Double) derives JsonCodec

/** From `from` seconds on, the song runs at `bpm` with a beat landing at `beatAt` (any one of its
  * beats): a medley changes tempo between its songs.
  */
final case class Tempo(from: Double, bpm: Double, beatAt: Double) derives JsonCodec:
  def beat: Double = 60.0 / bpm

/** A piece's rehearsal cues, which the leaders mark, and its song's beat grid that marks snap to
  * and nudges and lead-ins count along: from the start, any beat at `firstBeat` and `bpm` beats a
  * minute; then each of `tempos` takes over from its `from`.
  */
final case class CueSheet(cues: List[Cue] = Nil, bpm: Double = 120.0, firstBeat: Double = 0.0, tempos: List[Tempo] = Nil)
    derives JsonCodec:
  /** The tempo in force at `t`. */
  def tempoAt(t: Double): Tempo =
    tempos.filter(_.from <= t + 1e-6).maxByOption(_.from).getOrElse(Tempo(0, bpm, firstBeat))

  /** One beat at the start of the song. */
  def beat: Double = 60.0 / bpm

  /** One count's length at `t`. */
  def beatAt(t: Double): Double = tempoAt(t).beat

  /** The beat nearest `t`, on the grid of the tempo there. */
  def snap(t: Double): Double =
    val g = tempoAt(t)
    math.max(0, g.beatAt + math.round((t - g.beatAt) / g.beat) * g.beat)

  /** `counts` beats on from `t` (back when negative), each the length the song has there. */
  def countFrom(t: Double, counts: Int): Double =
    val step = if counts < 0 then -1 else 1
    (0 until counts.abs).foldLeft(t)((at, _) => math.max(0, at + step * beatAt(if step < 0 then at - 1e-3 else at)))

  def nudge(c: Cue, counts: Int): Cue = c.copy(at = countFrom(c.at, counts))

  /** Where playback starts for a cue: `leadCounts` beats before it. */
  def startFor(c: Cue, leadCounts: Int): Double = countFrom(c.at, -leadCounts)

  def withTempo(t: Tempo): CueSheet = copy(tempos = (t :: tempos.filterNot(_.from == t.from)).sortBy(_.from))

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
  val MaxTempos = 50

  /** Before anyone has marked a piece: Uprising's official cut has a measured grid
    * (dance-formations/audio/beats.json); other songs start at a plain 120.
    */
  def defaultFor(piece: String): CueSheet =
    if piece == Butte.Uprising then CueSheet(bpm = 128.0, firstBeat = 0.334) else CueSheet()

  /** Trimmed names (a blank one reads "Cue"), in song order. */
  def clean(s: CueSheet): CueSheet =
    s.copy(
      cues = s.cues.map(c => c.copy(name = Option(c.name.trim).filter(_.nonEmpty).getOrElse("Cue"))).sortBy(_.at),
      tempos = s.tempos.sortBy(_.from),
    )

  /** Why this sheet can't be saved, if it can't. */
  def problems(s: CueSheet): List[String] =
    List(
      Option.when(!(s.bpm >= 40 && s.bpm <= 250))("beats per minute must be between 40 and 250"),
      Option.when(!(s.firstBeat >= 0 && s.firstBeat < 10))("the first beat must be within the first 10 seconds"),
      Option.when(s.tempos.size > MaxTempos)(s"at most $MaxTempos tempo changes"),
      Option.when(s.tempos.exists(t => !(t.bpm >= 40 && t.bpm <= 250)))("a tempo change's beats per minute must be between 40 and 250"),
      Option.when(s.tempos.exists(t => !(t.from > 0 && t.from <= 3600 && t.beatAt >= 0 && t.beatAt <= 3600)))("a tempo change is outside the song"),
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
