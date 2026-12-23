package com.billding.list

import com.billding.list.Api.*
import com.billding.platform.text.*

/** What a write does to the drawn list before the server answers (the Outbox may hold it for a
  * while with no signal). Rough on purpose: the server's view replaces it as soon as it comes, with
  * its own parsing, merging and sections.
  */
object Local:
  /** Applies `f` to every row; empty sections go and the checked count follows. */
  def rows(f: Row => Option[Row])(v: ListView): ListView = settle(v.copy(sections = v.sections.map(s => s.copy(rows = s.rows.flatMap(f)))))

  /** New pieces, as typed, until the server says where they go: under Other on a store list,
    * under the person on a gift list ("Ana: scarf", and the pieces after it), else in the one
    * group there is.
    */
  def added(pieces: List[Piece], kind: String = Kind.Groceries)(v: ListView): ListView =
    pieces.foldLeft((v, Anyone)) { case ((acc, lastFor), p) =>
      val (group, name) = kind match
        case k if Kind.storeLike(k) => ("Other", p.text)
        case Kind.Gifts             => forWhom(p.text).getOrElse((lastFor, p.text))
        case _                      => ("", p.text)
      (put(Row(p.id, name, "", "", Nil, "", "", group, checked = false))(acc), if kind == Kind.Gifts then group else lastFor)
    }._1

  /** Rows still to get that weren't there before, while the same trip goes on. */
  def addedDuringTrip(before: ListView, now: ListView): List[Row] =
    if now.trip.isEmpty || before.trip.map(_.id) != now.trip.map(_.id) then Nil
    else
      val had = before.sections.flatMap(_.rows).map(_.id).toSet
      now.sections.flatMap(_.rows).filter(r => !r.checked && !had(r.id))

  /** "Bill added eggs and milk"; "Bill added 6 items" when there are many. */
  def sayAdded(rows: List[Row]): String =
    val people = rows.map(_.addedBy).distinct.map { who =>
      val names = rows.filter(_.addedBy == who).map(_.name)
      s"$who added ${if names.size > 4 then Phrase.count(names.size, "item") else Phrase.and(names)}"
    }
    people.mkString("; ")

  /** Uncheck all: every row unticked. */
  def uncheckedAll(v: ListView): ListView = rows(r => Some(r.copy(checked = false)))(v)

  /** Undo for Uncheck all: these rows ticked again. */
  def checkedAgain(ids: Set[String])(v: ListView): ListView = rows(r => Some(if ids(r.id) then r.copy(checked = true) else r))(v)

  /** A list's look changed; the server redraws it in that look. */
  def kind(kind: String)(v: ListView): ListView = v.copy(list = v.list.copy(kind = kind))

  def checked(id: String, on: Boolean)(v: ListView): ListView = rows(r => Some(if r.id == id then r.copy(checked = on) else r))(v)

  def removed(id: String)(v: ListView): ListView = rows(r => Option.when(r.id != id)(r))(v)

  /** A row back (Undo), at the end of its section, unless it's already there. */
  def put(row: Row)(v: ListView): ListView =
    if v.sections.exists(_.rows.exists(_.id == row.id)) then v
    else if v.sections.exists(_.name == row.section) then
      settle(v.copy(sections = v.sections.map(s => if s.name == row.section then s.copy(rows = s.rows :+ row) else s)))
    else settle(v.copy(sections = v.sections :+ SectionView(row.section, List(row))))

  def edited(id: String, change: ItemEdit)(v: ListView): ListView =
    v.sections.flatMap(_.rows).find(_.id == id).fold(v) { r =>
      val next = r.copy(name = change.name.getOrElse(r.name), note = change.note.getOrElse(r.note), section = change.section.getOrElse(r.section))
      if next.section == r.section then rows(x => Some(if x.id == id then next else x))(v) else put(next)(removed(id)(v))
    }

  /** Done shopping: checked rows go, and the trip ends. */
  def done(v: ListView): ListView = rows(r => Option.when(!r.checked)(r))(v).copy(trip = None)

  /** Undo for Done shopping: what was checked comes back, and the trip with it. */
  def undone(before: ListView)(v: ListView): ListView =
    before.sections.flatMap(_.rows).filter(_.checked).foldLeft(v)((acc, r) => put(r)(acc)).copy(trip = before.trip.orElse(v.trip))

  /** An aisle locked (or unlocked) for a row; the server regroups it under "Aisle N". */
  def aisle(id: String, aisle: Option[Int])(v: ListView): ListView =
    rows(r => Some(if r.id == id then r.copy(aisle = aisle, askAisle = false) else r))(v)

  /** Skip on the aisle prompt: not asked again at this store. */
  def skipped(id: String)(v: ListView): ListView = rows(r => Some(if r.id == id then r.copy(askAisle = false) else r))(v)

  def tripAt(trip: Trip)(v: ListView): ListView = v.copy(trip = Some(v.trip.fold(trip)(_.copy(store = trip.store))))

  /** A recipe's rows that held only its amounts go; rows with other amounts wait for the server. */
  def recipeRemoved(recipeId: String)(v: ListView): ListView = rows(r => Option.unless(onlyFrom(recipeId)(r))(r))(v)

  /** The rows [[recipeRemoved]] takes away, to put back on Undo before the server answers. */
  def recipeRows(recipeId: String)(v: ListView): List[Row] = v.sections.flatMap(_.rows).filter(onlyFrom(recipeId))

  private def onlyFrom(recipeId: String)(r: Row): Boolean = r.recipes.map(_.id) == List(recipeId) && r.sources.size <= 1 && !r.checked

  def renamed(name: String)(v: ListView): ListView = v.copy(list = v.list.copy(name = name))

  def archived(on: Boolean)(v: ListView): ListView = v.copy(list = v.list.copy(archived = on))

  private def settle(v: ListView): ListView =
    val kept = v.sections.filter(_.rows.nonEmpty)
    v.copy(sections = kept, checked = kept.flatMap(_.rows).count(_.checked), list = v.list.copy(open = kept.flatMap(_.rows).count(!_.checked)))
