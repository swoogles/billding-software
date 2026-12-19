package com.billding.dance

/** A piece's dancers come in up to five named groups, each with its own colour. Groups are
  * numbered on from each other, so the order they were made in is the order of their first dancer.
  */
object Groups:
  val Max     = 5
  val MaxName = 12

  /** Group names in the order they were made. */
  def order(teams: Map[String, List[Int]]): List[String] =
    teams.toList.sortBy((t, ns) => (ns.minOption.getOrElse(Int.MaxValue), t)).map(_._1)

  /** Each group's place in that order, which picks its colour. */
  def index(teams: Map[String, List[Int]]): Map[String, Int] = order(teams).zipWithIndex.toMap

  /** The next unused one-letter name: A, B, C… */
  def nextName(taken: Seq[String]): String =
    ('A' to 'Z').map(_.toString).find(n => !taken.exists(_.equalsIgnoreCase(n))).getOrElse("?")
