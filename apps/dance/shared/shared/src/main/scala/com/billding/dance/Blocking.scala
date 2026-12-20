package com.billding.dance

import zio.json.*

/** A formation partway through a section: `at` counts after the section starts, everyone walks
  * over `counts` counts to these spots. The editor calls them b, c, d…; dancers only ever see the
  * section's name.
  */
final case class Sub(at: Int, spots: Map[String, List[Double]], counts: Int = 2) derives JsonCodec

/** One section's formation: where every dancer stands (u, v, in stage squares from centre, as in
  * StagePlan), how many counts they take to walk there from the section before, and any
  * formations later in the same section (`subs`, in order).
  */
final case class SectionSpots(spots: Map[String, List[Double]], counts: Int = 4, subs: List[Sub] = Nil) derives JsonCodec:
  /** The section's formations in order: its own (at 0), then each sub-formation. */
  def parts: Vector[Sub] = (Sub(0, spots, counts) +: subs.sortBy(_.at)).toVector

  /** Formation `i` alone, to edit (moving, mirroring, its counts) with the methods below. */
  def part(i: Int): SectionSpots = parts.lift(i).fold(this)(p => SectionSpots(p.spots, p.counts))

  /** Formation `i` replaced by `p` (and a sub-formation moved to `at` counts in, if given). */
  def withPart(i: Int, p: SectionSpots, at: Option[Int] = None): SectionSpots =
    if i <= 0 then copy(spots = p.spots, counts = p.counts)
    else
      val subsSorted = subs.sortBy(_.at)
      subsSorted.lift(i - 1).fold(this)(old =>
        copy(subs = subsSorted.updated(i - 1, Sub(at.getOrElse(old.at), p.spots, p.counts)).sortBy(_.at)))

  /** Formation `i` (a sub-formation) moved to start `to` counts in, the ones after it moving by the
    * same amount so the order never changes. Nothing goes past the section's `room` counts: the last
    * ones bunch up a count apart at its end instead; and any earlier ones it runs into are pushed
    * back a count apart, never before the section's own formation.
    */
  def shifted(i: Int, to: Int, room: Int): SectionSpots =
    val ps = parts
    if i <= 0 || i >= ps.size then this
    else
      val (lo, hi) = SectionSpots.startRange(ps.size, i, room)
      val target   = to.max(lo).min(hi)
      val delta    = target - ps(i).at
      val ats      = ps.map(_.at).toArray
      for k <- i until ats.length do ats(k) += delta
      for k <- i + 1 until ats.length do ats(k) = ats(k).min(room - 1 - (ats.length - 1 - k))
      for k <- i - 1 to 1 by -1 do ats(k) = ats(k).min(ats(k + 1) - 1)
      copy(subs = ps.toList.zip(ats).drop(1).map((p, at) => p.copy(at = at)))

  def withoutPart(i: Int): SectionSpots = if i <= 0 then this else copy(subs = subs.sortBy(_.at).patch(i - 1, Nil, 1))

  /** Where everyone ends up by the end of the section. */
  def last: SectionSpots = part(parts.size - 1)

  def spot(d: String): (Double, Double) = spots.get(d).collect { case List(u, v) => (u, v) }.getOrElse((0.0, 0.0))

  def moved(ds: Iterable[String], du: Double, dv: Double): SectionSpots =
    copy(spots = spots ++ ds.map(d => d -> spot(d)).map((d, p) => d -> List(p._1 + du, p._2 + dv)))

  /** Stage left and right swapped for `ds`: the same shape, mirrored across the centre line. */
  def mirrored(ds: Iterable[String]): SectionSpots =
    copy(spots = spots ++ ds.map(d => d -> spot(d)).map((d, p) => d -> List(if p._1 == 0 then 0.0 else -p._1, p._2)))

  def swapped(a: String, b: String): SectionSpots = copy(spots = spots + (a -> spots(b)) + (b -> spots(a)))

/** A piece's formations as the leaders make them on a phone: one per section of the song (its
  * cues, by id), some still empty. The stage map plays them as a StagePlan: each section's
  * formation is reached `counts` beats after the section starts.
  */
final case class Blocking(stage: StageSize, teams: Map[String, List[Int]], sections: Map[String, SectionSpots] = Map.empty,
    names: Map[String, String] = Map.empty) derives JsonCodec:
  def dancers: List[String] = teams.values.flatten.toList.sorted.map(_.toString)

  /** Every formation's moment in the song, in order: (when everyone starts walking to it, the
    * section's name, its spots, its counts). A sub-formation that would start after the next section
    * has begun is left out.
    */
  def moments(sheet: CueSheet): List[(Double, String, Map[String, List[Double]], Int)] =
    val cues = sheet.cues.sortBy(_.at)
    cues.zipWithIndex.flatMap { (c, i) =>
      val end = cues.lift(i + 1).fold(Double.PositiveInfinity)(_.at)
      sections.get(c.id).toList.flatMap(_.parts.toList.map(p => (c.at + p.at * sheet.beat, c.name, p.spots, p.counts)))
        .filter(_._1 < end - 0.01)
    }

  /** Which section (its place in song order) and which of its formations is up `t` seconds into
    * the song: the last to have started. None before the first section.
    */
  def whereAt(sheet: CueSheet, t: Double): Option[(Int, Int)] =
    val cues = sheet.cues.sortBy(_.at)
    Option(cues.lastIndexWhere(_.at <= t + 0.01)).filter(_ >= 0).map { i =>
      val end = cues.lift(i + 1).fold(Double.PositiveInfinity)(_.at)
      (i, sections.get(cues(i).id).fold(0)(s => s.parts.lastIndexWhere { p =>
        val at = cues(i).at + p.at * sheet.beat
        at <= t + 0.01 && at < end - 0.01
      }.max(0)))
    }

  /** The formations in song order, as the stage map plays them, or None while every section is empty. */
  def plan(sheet: CueSheet): Option[StagePlan] =
    val ms = moments(sheet)
    Option.when(ms.nonEmpty) {
      // Each formation holds until the next one starts, then everyone walks over its counts (cut
      // short if the one after that comes first).
      val walks = ms.zipWithIndex.map { case ((t, _, _, counts), i) =>
        math.min(counts * sheet.beat, ms.lift(i + 1).fold(Double.PositiveInfinity)(_._1 - t))
      }
      val (formations, _) = ms.zipWithIndex.foldLeft((Vector.empty[Formation], 0.0)) { case ((acc, from), ((_, name, spots, _), i)) =>
        val next = ms.lift(i + 1)
        val walk = next.fold(0.0)(_ => walks(i + 1))
        val hold = next.fold(0.0)(n => math.max(0, n._1 - from))
        (acc :+ Formation(name, hold, walk, spots), from + hold + walk)
      }
      StagePlan(stage, teams, formations.toList, names)
    }

object SectionSpots:
  /** The counts formation `i` of `n` can start at, so every formation keeps its own count in order
    * inside a section `room` counts long.
    */
  def startRange(n: Int, i: Int, room: Int): (Int, Int) = (i, math.max(i, room - (n - i)))

object Blocking:
  val Counts: List[Int] = List(2, 4, 8, 16)
  val MaxDancers = 60
  val MaxDancerName = 24

  /** Names as the leaders typed them, tidied: trimmed, blanks dropped, only for dancers in the piece. */
  def tidyNames(b: Blocking, names: Map[String, String]): Map[String, String] =
    val everyone = b.dancers.toSet
    names.view.mapValues(_.trim).filter((d, n) => n.nonEmpty && everyone(d)).toMap

  /** Why a set of names can't be saved, if it can't. */
  def nameProblems(b: Blocking, names: Map[String, String]): List[String] =
    List(
      Option.when(names.keys.exists(d => !b.dancers.contains(d)))("a name is for a dancer who isn't in the piece"),
      Option.when(names.values.exists(_.trim.length > MaxDancerName))(s"a name is at most $MaxDancerName characters"),
    ).flatten

  /** Every section filled from an uploaded plan, as the stage stood when each section started. */
  def from(plan: StagePlan, sheet: CueSheet): Blocking =
    Blocking(plan.stage, plan.teams, sheet.cues.map { c =>
      val m = plan.at(c.at + 0.01)
      c.id -> SectionSpots(m.spots.map((d, p) => d -> List(p._1, p._2)))
    }.toMap, plan.names)

  /** A new piece's roster: each group (name, how many) numbered on from the one before, everyone
    * in rows across the stage in the first section.
    */
  def start(stage: StageSize, groups: List[(String, Int)], first: Option[Cue]): Blocking =
    val sized   = groups.filter(_._2 > 0)
    val starts  = sized.scanLeft(1)(_ + _._2)
    val teams   = sized.zip(starts).map { case ((g, n), from) => g -> (from until from + n).toList }.toMap
    val all     = (1 until starts.last).map(_.toString).toList
    val perRow  = math.max(1, math.min(all.size, math.floor(stage.half_width * 2 / 1.5).toInt))
    val rows    = all.grouped(perRow).toList
    val spots = rows.zipWithIndex.flatMap { (row, r) =>
      val v = math.round(((r - (rows.size - 1) / 2.0) * 1.5) * 2) / 2.0
      row.zipWithIndex.map((d, i) => d -> List(math.round(((i - (row.size - 1) / 2.0) * 1.5) * 2) / 2.0, v))
    }.toMap
    Blocking(stage, teams, first.map(c => c.id -> SectionSpots(spots)).toMap)

  /** Everyone in rows across the stage in number order, 1 at the back on the left, spread evenly
    * over the floor so each dancer is easy to tap: a blank slate to rebuild a formation from.
    * Spots land on half squares when there's room for it.
    */
  def grid(stage: StageSize, dancers: List[String]): Map[String, List[Double]] =
    val ds   = dancers.distinct.sortBy(d => (d.toIntOption.getOrElse(Int.MaxValue), d))
    val n    = math.max(1, ds.size)
    val (w, d) = (stage.half_width * 2, stage.half_depth * 2)
    val cols = math.min(n, math.max(1, math.ceil(math.sqrt(n * w / d)).toInt))
    val rows = math.ceil(n.toDouble / cols).toInt
    val (du, dv) = (w / cols, d / rows)
    def snap(x: Double, gap: Double) = if gap >= 1 then math.round(x * 2) / 2.0 else x
    ds.zipWithIndex.map { (dn, i) =>
      dn -> List(snap(-stage.half_width + (i % cols + 0.5) * du, du), snap(-stage.half_depth + (i / cols + 0.5) * dv, dv))
    }.toMap

  val MaxSubs = 25

  /** Why a section can't be saved, if it can't. */
  def sectionProblems(b: Blocking, s: SectionSpots): List[String] =
    List(
      Option.when(s.subs.size > MaxSubs)(s"at most $MaxSubs formations in a section"),
      Option.when(s.subs.exists(x => x.at < 1 || x.at > 512))("a formation starts outside its section"),
      Option.when(s.subs.map(_.at).distinct.size != s.subs.size)("two formations start on the same count"),
    ).flatten ++ s.parts.toList.flatMap(p => formationProblems(b, SectionSpots(p.spots, p.counts))).distinct

  private def formationProblems(b: Blocking, s: SectionSpots): List[String] =
    val (w, d) = (b.stage.half_width + b.stage.wing, b.stage.half_depth)
    List(
      Option.when(!b.dancers.forall(n => s.spots.get(n).exists(_.size == 2)))("it doesn't place every dancer"),
      Option.when(s.spots.size != b.dancers.size)("it places someone who isn't in the piece"),
      Option.when(s.spots.values.flatten.exists(_.isNaN))("a spot isn't a number"),
      Option.when(s.spots.values.exists { case List(u, v) => math.abs(u) > w + 0.01 || math.abs(v) > d + 0.01; case _ => false })
        ("someone is off the stage"),
      Option.when(s.counts < 1 || s.counts > 64)("the counts must be between 1 and 64"),
    ).flatten

  /** Why a whole set of formations can't be saved, if it can't. */
  def problems(b: Blocking): List[String] =
    List(
      Option.when(b.dancers.isEmpty)("there are no dancers"),
      Option.when(b.dancers.size > MaxDancers)(s"at most $MaxDancers dancers"),
      Option.when(b.dancers.distinct.size != b.dancers.size)("a dancer is in two groups"),
      Option.when(b.teams.size > Groups.Max)(s"at most ${Groups.Max} groups"),
      Option.when(b.teams.keys.exists(t => t.trim.isEmpty || t.length > Groups.MaxName))("a group needs a short name"),
      Option.when(!(b.stage.half_width > 0 && b.stage.half_width <= 30 && b.stage.half_depth > 0 && b.stage.half_depth <= 30
        && b.stage.wing >= 0 && b.stage.wing <= 10))("the stage size isn't sensible"),
      Option.when(b.sections.size > CueSheet.MaxCues)(s"at most ${CueSheet.MaxCues} sections"),
      Option.when(b.sections.keys.exists(k => k.isEmpty || k.length > 64))("a section has a bad id"),
    ).flatten ++ nameProblems(b, b.names) ++ b.sections.values.flatMap(sectionProblems(b, _)).toList.distinct
