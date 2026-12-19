package com.billding.dance

import zio.json.*

/** One section's formation: where every dancer stands (u, v, in stage squares from centre, as in
  * StagePlan), and how many counts they take to walk there from the section before.
  */
final case class SectionSpots(spots: Map[String, List[Double]], counts: Int = 4) derives JsonCodec:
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
final case class Blocking(stage: StageSize, teams: Map[String, List[Int]], sections: Map[String, SectionSpots] = Map.empty)
    derives JsonCodec:
  def dancers: List[String] = teams.values.flatten.toList.sorted.map(_.toString)

  /** The formations in song order, as the stage map plays them, or None while every section is empty. */
  def plan(sheet: CueSheet): Option[StagePlan] =
    val filled = sheet.cues.sortBy(_.at).flatMap(c => sections.get(c.id).map(c -> _))
    Option.when(filled.nonEmpty) {
      // Each formation holds until the next section starts, then everyone walks over its counts
      // (cut short if the section after that comes first).
      val walks = filled.zipWithIndex.map { case ((c, s), i) =>
        val room = filled.lift(i + 1).fold(Double.PositiveInfinity)(_._1.at - c.at)
        math.min(s.counts * sheet.beat, room)
      }
      val (formations, _) = filled.zipWithIndex.foldLeft((Vector.empty[Formation], 0.0)) { case ((acc, from), ((c, s), i)) =>
        val next = filled.lift(i + 1)
        val walk = next.fold(0.0)(_ => walks(i + 1))
        val hold = next.fold(0.0)(n => math.max(0, n._1.at - from))
        (acc :+ Formation(c.name, hold, walk, s.spots), from + hold + walk)
      }
      StagePlan(stage, teams, formations.toList)
    }

object Blocking:
  val Counts: List[Int] = List(2, 4, 8, 16)
  val MaxDancers = 60

  /** Every section filled from an uploaded plan, as the stage stood when each section started. */
  def from(plan: StagePlan, sheet: CueSheet): Blocking =
    Blocking(plan.stage, plan.teams, sheet.cues.map { c =>
      val m = plan.at(c.at + 0.01)
      c.id -> SectionSpots(m.spots.map((d, p) => d -> List(p._1, p._2)))
    }.toMap)

  /** A new piece's roster: `x` dancers on one team and `o` on the other, the first section in
    * rows across the stage.
    */
  def start(stage: StageSize, x: Int, o: Int, first: Option[Cue]): Blocking =
    val teams   = Map("X" -> (1 to x).toList, "O" -> ((x + 1) to (x + o)).toList).filter(_._2.nonEmpty)
    val all     = (1 to (x + o)).map(_.toString).toList
    val perRow  = math.max(1, math.min(all.size, math.floor(stage.half_width * 2 / 1.5).toInt))
    val rows    = all.grouped(perRow).toList
    val spots = rows.zipWithIndex.flatMap { (row, r) =>
      val v = math.round(((r - (rows.size - 1) / 2.0) * 1.5) * 2) / 2.0
      row.zipWithIndex.map((d, i) => d -> List(math.round(((i - (row.size - 1) / 2.0) * 1.5) * 2) / 2.0, v))
    }.toMap
    Blocking(stage, teams, first.map(c => c.id -> SectionSpots(spots)).toMap)

  /** Why a section can't be saved, if it can't. */
  def sectionProblems(b: Blocking, s: SectionSpots): List[String] =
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
      Option.when(b.dancers.distinct.size != b.dancers.size)("a dancer is on two teams"),
      Option.when(!(b.stage.half_width > 0 && b.stage.half_width <= 30 && b.stage.half_depth > 0 && b.stage.half_depth <= 30
        && b.stage.wing >= 0 && b.stage.wing <= 10))("the stage size isn't sensible"),
      Option.when(b.sections.size > CueSheet.MaxCues)(s"at most ${CueSheet.MaxCues} sections"),
      Option.when(b.sections.keys.exists(k => k.isEmpty || k.length > 64))("a section has a bad id"),
    ).flatten ++ b.sections.values.flatMap(sectionProblems(b, _)).toList.distinct
