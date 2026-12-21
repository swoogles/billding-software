package com.billding.list

import com.billding.list.Api.*

/** The order a list is drawn in at a store: the store's learned section order, and, during a trip
  * there, the items whose aisle is locked under "Aisle N" groups.
  *
  *   - Learning: each trip at a store ranks the sections by when their first item was checked off,
  *     spread from 0 (first) to 1 (last), and the store keeps a running average per section.
  *   - A section the store hasn't seen yet follows the section before it in the fixed order (or,
  *     with none seen before it, comes first, in the fixed order), so a new store walks the fixed
  *     order and a half-learned one keeps unseen sections near their usual neighbours.
  *   - Aisle groups go in number order and slot into that walk: each one sits where the earliest
  *     of its items' sections comes, but never before a lower-numbered aisle. So Produce (no
  *     aisle numbers) still comes first when the store starts with it, and the aisles run 2, 5, 9
  *     down the middle, with the sections they hold nothing from in between.
  */
object Walk:
  /** One trip's lesson: sections in order of their first check-off, ranked 0 to 1. A trip that
    * touched fewer than two sections teaches nothing.
    */
  def ranks(sectionsInCheckOrder: List[String]): List[(String, Double)] =
    val firsts = sectionsInCheckOrder.distinct
    if firsts.size < 2 then Nil else firsts.zipWithIndex.map((s, i) => s -> i.toDouble / (firsts.size - 1))

  private val Step = 1e-3

  /** Where each fixed section comes at a store, from what it has learned (lower comes first). */
  def positions(learned: Map[String, Double]): Map[String, Double] =
    Sections.zipWithIndex.map { (s, i) =>
      val at = learned.get(s).getOrElse {
        val before = Sections.take(i).zipWithIndex.reverse.collectFirst { case (p, j) if learned.contains(p) => learned(p) + (i - j) * Step }
        before.getOrElse(-1.0 + i * Step)
      }
      s -> at
    }.toMap

  /** The rows (already in order within a group) as groups in walk order. With `byAisle`, rows
    * with an aisle come under "Aisle N"; otherwise everything is under its section.
    */
  def groups(rows: List[Row], learned: Map[String, Double], byAisle: Boolean): List[SectionView] =
    val pos                 = positions(learned)
    def at(section: String) = pos.getOrElse(section, pos(SectionGuess.Other))
    val (aisled, rest)      = if byAisle then rows.partition(_.aisle.isDefined) else (Nil, rows)
    val sections = rest.groupBy(r => if SectionGuess.isSection(r.section) then r.section else SectionGuess.Other).toList.map { (name, rs) =>
      (at(name), 1, 0, SectionView(name, rs))
    }
    val aisles = aisled.groupBy(_.aisle.get).toList.sortBy(_._1)
      .scanLeft((Double.MinValue, Option.empty[(Int, List[Row])])) { case ((floor, _), (n, rs)) =>
        val p = rs.map(r => at(r.section)).min max floor
        (p, Some((n, rs)))
      }
      .collect { case (p, Some((n, rs))) => (p, 0, n, SectionView(s"Aisle $n", rs)) }
    (sections ++ aisles).sortBy((p, kind, n, _) => (p, kind, n)).map(_._4)
