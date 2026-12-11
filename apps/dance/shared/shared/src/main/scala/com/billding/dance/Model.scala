package com.billding.dance

import zio.json.*
import zio.json.ast.Json

/** A dance piece as the choreographer sketches it: teams of unnumbered dancers (X's and O's) and
  * the formations they stand in. The JSON is the same as the dance-formations tools' piece.json
  * (stage, teams, formations with "X"/"O" spot lists), so a download goes straight into
  * `./rebuild.sh`, which numbers the dancers and builds the Choreographic file.
  *
  * Coordinates are grid squares from centre stage: u runs left (-) to right (+) as the audience
  * sees it, v from backstage (-) to the audience (+).
  */
final case class Stage(
  half_width: Double = 7,
  half_depth: Double = 5,
  wing: Double = 2,
  snap: Double = 0.5,
) derives JsonCodec

/** How long a formation is held, or how long the move to the next one takes: counts ("4c"),
  * eights ("1e") or seconds ("1.5"). Numbers in imported JSON are read as seconds.
  */
opaque type Timing = String
object Timing:
  def apply(s: String): Timing = s.trim
  extension (t: Timing)
    def text: String = t
    /** Seconds, given the length of one count. None when it isn't a timing at all. */
    def seconds(beat: Double): Option[Double] =
      val s = t.trim
      if s.endsWith("c") then s.dropRight(1).toDoubleOption.map(_ * beat)
      else if s.endsWith("e") then s.dropRight(1).toDoubleOption.map(_ * 8 * beat)
      else s.toDoubleOption
  given JsonEncoder[Timing] = JsonEncoder.string.contramap(_.text)
  given JsonDecoder[Timing] = JsonDecoder[Json].mapOrFail {
    case Json.Str(s) => Right(Timing(s))
    case Json.Num(n) => Right(Timing(BigDecimal(n).bigDecimal.stripTrailingZeros.toPlainString))
    case other       => Left(s"a timing must be like \"4c\", not $other")
  }

/** One formation: every team's spots. A spot is [u, v], or [u, v, n] to pin dancer n there. */
final case class Formation(
  name: String,
  hold: Timing = Timing("4c"),
  transition: Timing = Timing("4c"),
  X: List[List[Double]] = Nil,
  O: List[List[Double]] = Nil,
  note: Option[String] = None,
) derives JsonCodec:
  def team(t: String): List[List[Double]] = if t == "X" then X else O
  def withTeam(t: String, spots: List[List[Double]]): Formation = if t == "X" then copy(X = spots) else copy(O = spots)

final case class Piece(
  stage: Stage = Stage(),
  teams: Map[String, List[Int]] = Piece.DefaultTeams,
  formations: List[Formation] = Nil,
  /** Seconds per count of the music (the official cut of Uprising is 128 BPM). */
  beat_seconds: Double = Piece.DefaultBeat,
) derives JsonCodec:
  def teamNames: List[String] = Piece.TeamOrder.filter(teams.contains)
  def size(team: String): Int = teams.get(team).map(_.size).getOrElse(0)

object Piece:
  val TeamOrder    = List("X", "O")
  val DefaultTeams = Map("X" -> (1 to 12).toList, "O" -> (13 to 18).toList)
  val DefaultBeat  = 0.46876
  val MaxFormations = 300
  val MaxTitle      = 80

  /** A fresh piece: one formation with each team in a line, X's in front. */
  def starter(teams: Map[String, List[Int]] = DefaultTeams): Piece =
    def line(n: Int, v: Double) = (0 until n).toList.map(i => List(Stage().snapTo(i - (n - 1) / 2.0), v))
    Piece(teams = teams, formations = List(Formation("Opening", X = line(teams("X").size, 1), O = line(teams("O").size, -1))))

  /** Everything wrong with a piece, in words; empty when it's fine to save. */
  def problems(p: Piece): List[String] =
    val teamProblems =
      if p.teams.keySet != Set("X", "O") then List("a piece needs exactly two teams, X and O")
      else
        val ids = p.teams.values.flatten.toList
        if ids.distinct.size != ids.size then List("a dancer is in both teams") else Nil
    val count = if p.formations.isEmpty then List("a piece needs at least one formation")
                else if p.formations.size > MaxFormations then List(s"at most $MaxFormations formations") else Nil
    val limitU = p.stage.half_width + p.stage.wing
    val perFormation = p.formations.zipWithIndex.flatMap { (f, i) =>
      val label = if f.name.trim.nonEmpty then f.name else s"formation ${i + 1}"
      val name  = if f.name.trim.isEmpty then List(s"formation ${i + 1} needs a name") else Nil
      val sizes = p.teamNames.flatMap(t =>
        if f.team(t).size != p.size(t) then List(s"$label: team $t has ${p.size(t)} dancers but ${f.team(t).size} spots") else Nil)
      val shape = p.teamNames.flatMap(t => f.team(t)).collect {
        case s if s.size != 2 && s.size != 3 => s"$label: a spot must be [u, v] or [u, v, dancer]"
        case s if s.size >= 2 && (s(0).abs > limitU + 1e-9 || s(1).abs > p.stage.half_depth + 1e-9) =>
          s"$label: a spot (${s(0)}, ${s(1)}) is off the stage"
      }.distinct
      val times = List("hold" -> f.hold, "move" -> f.transition).collect {
        case (what, t) if t.seconds(p.beat_seconds).forall(s => s < 0 || s > 600) => s"$label: the $what time \"${t.text}\" should be like 4c, 1e or 1.5"
      }
      name ++ sizes ++ shape ++ times
    }
    teamProblems ++ count ++ perFormation

extension (s: Stage)
  def snapTo(x: Double): Double = if s.snap <= 0 then x else math.round(x / s.snap) * s.snap

/** Who goes where between two formations: within each team, the matching with the least total
  * walking (the Hungarian algorithm), as the dance-formations tools number dancers. The shortest
  * total never has two paths crossing, so a preview doesn't show lines flipping through each other.
  */
object Matching:
  /** For each spot in `from`, the index of the spot in `to` that dancer walks to. */
  def walk(from: List[List[Double]], to: List[List[Double]]): Vector[Int] =
    val n = math.min(from.size, to.size)
    if n == 0 then Vector.empty
    else
      val cost = Array.tabulate(n, n)((i, j) => dist(from(i), to(j)))
      hungarian(cost)

  def dist(a: List[Double], b: List[Double]): Double = math.hypot(a(0) - b(0), a(1) - b(1))

  /** Min-cost perfect matching on a square matrix: the column for each row. */
  def hungarian(cost: Array[Array[Double]]): Vector[Int] =
    val n   = cost.length
    val inf = Double.PositiveInfinity
    val u   = Array.fill(n + 1)(0.0)
    val v   = Array.fill(n + 1)(0.0)
    val p   = Array.fill(n + 1)(0)
    val way = Array.fill(n + 1)(0)
    for i <- 1 to n do
      p(0) = i
      var j0   = 0
      val minv = Array.fill(n + 1)(inf)
      val used = Array.fill(n + 1)(false)
      var done = false
      while !done do
        used(j0) = true
        val i0    = p(j0)
        var delta = inf
        var j1    = 0
        for j <- 1 to n if !used(j) do
          val cur = cost(i0 - 1)(j - 1) - u(i0) - v(j)
          if cur < minv(j) then { minv(j) = cur; way(j) = j0 }
          if minv(j) < delta then { delta = minv(j); j1 = j }
        for j <- 0 to n do
          if used(j) then { u(p(j)) += delta; v(j) -= delta }
          else minv(j) -= delta
        j0 = j1
        if p(j0) == 0 then done = true
      while j0 != 0 do
        val j1 = way(j0)
        p(j0) = p(j1)
        j0 = j1
    val res = Array.fill(n)(0)
    for j <- 1 to n do res(p(j) - 1) = j - 1
    res.toVector
