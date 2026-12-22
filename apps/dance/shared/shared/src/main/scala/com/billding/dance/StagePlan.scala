package com.billding.dance

import com.billding.platform.text.*
import zio.json.*

/** A piece's formations, as dance-formations builds them for Choreographic (its numbered file,
  * `piece.flat.numbered.json`): each formation holds for `hold` seconds, then everyone moves to
  * the next one over `transition` seconds, from the start of the song. Positions are in stage
  * units from centre: `u` to the right as the audience sees it, `v` toward the audience.
  */
final case class StagePlan(stage: StageSize, teams: Map[String, List[Int]], formations: List[Formation],
    names: Map[String, String] = Map.empty) derives JsonCodec:
  /** Every dancer's number, in order. */
  val dancers: List[String] = teams.values.flatten.toList.sorted.map(_.toString)

  /** Which group each dancer is in. */
  val teamOf: Map[String, String] = teams.toList.flatMap((t, ns) => ns.map(_.toString -> t)).toMap

  /** What the group calls each dancer: their team and place in it ("X4", "O1"), as in Choreographic. */
  val label: Map[String, String] =
    teams.toList.flatMap((t, ns) => ns.sorted.zipWithIndex.map((n, i) => n.toString -> s"$t${i + 1}")).toMap

  /** The name the leaders gave a dancer, if they gave one. */
  def nameOf(d: String): Option[String] = names.get(d).flatMap(_.nonBlank)

  /** How the list of dancers shows one: "Maya · X4 (#16)", or "X4 (#16)" without a name. */
  def choice(d: String): String = nameOf(d).fold(s"${label(d)} (#$d)")(n => s"$n · ${label(d)} (#$d)")

  private val starts: Vector[Double] = formations.scanLeft(0.0)((t, f) => t + f.hold + f.transition).toVector

  /** How long the whole plan runs. */
  def length: Double = starts.last

  /** Where everyone is `t` seconds into the song, and the formation they're in or moving from. */
  def at(t: Double): StagePlan.Moment =
    val i = math.max(0, starts.lastIndexWhere(_ <= t).min(formations.size - 1))
    val f = formations(i)
    val into = t - starts(i)
    val next = formations.lift(i + 1)
    val k = next.filter(_ => into > f.hold && f.transition > 0).fold(0.0)(_ => math.min(1, (into - f.hold) / f.transition))
    val spots = dancers.map { d =>
      val (x0, y0) = f.spot(d)
      val (x1, y1) = next.fold((x0, y0))(_.spot(d))
      d -> (x0 + (x1 - x0) * k, y0 + (y1 - y0) * k)
    }.toMap
    StagePlan.Moment(i, f.name, Option.when(k > 0)(next.get.name), spots)

object StagePlan:
  /** `moving`: the formation they're on their way to, if they're moving. */
  final case class Moment(index: Int, formation: String, moving: Option[String], spots: Map[String, (Double, Double)])

  val MaxFormations = 500

  /** What's wrong with a plan, if anything. */
  def problems(p: StagePlan): List[String] =
    val everyone = p.dancers.toSet
    List(
      Option.when(p.formations.isEmpty)("it has no formations"),
      Option.when(p.formations.size > MaxFormations)(s"it has more than $MaxFormations formations"),
      Option.when(everyone.isEmpty)("it has no dancers"),
      Option.when(p.stage.half_width <= 0 || p.stage.half_depth <= 0)("the stage has no size"),
      p.formations.find(f => f.hold < 0 || f.transition < 0 || f.hold.isNaN || f.transition.isNaN)
        .map(f => s"“${f.name}” has a negative time"),
      p.formations.find(f => everyone.exists(d => !f.dancers.get(d).exists(_.size == 2)))
        .map(f => s"“${f.name}” doesn't place every dancer"),
    ).flatten

  /** Reads an uploaded file: the numbered plan, or why it isn't one. */
  def read(json: String): Either[String, StagePlan] =
    json.fromJson[StagePlan].left.map(_ =>
      "That isn't a numbered formations file. Upload piece.flat.numbered.json from dance-formations.")
      .flatMap(p => problems(p) match
        case Nil => Right(p)
        case ps  => Left(s"That file can't be used: ${ps.mkString("; ")}."))

final case class StageSize(half_width: Double, half_depth: Double, wing: Double = 0) derives JsonCodec

final case class Formation(name: String, hold: Double, transition: Double, dancers: Map[String, List[Double]],
    note: Option[String] = None) derives JsonCodec:
  def spot(d: String): (Double, Double) = dancers.get(d).collect { case List(u, v) => (u, v) }.getOrElse((0.0, 0.0))

/** A piece's formations as the page gets them: `plan` is what the stage map plays (the leaders'
  * per-section formations when there are any, else an uploaded file), `blocking` what the editor
  * edits, and whether this person may edit them.
  */
final case class StageSheet(piece: String, plan: Option[StagePlan], canEdit: Boolean, blocking: Option[Blocking] = None)
    derives JsonCodec
