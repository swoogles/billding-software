package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}

/** Things to tick off, under headings: a to-do list, a shopping list. A tap anywhere on a row
  * ticks it (or unticks it); a ticked row is crossed out and dimmed. A row shows a name, an
  * optional line of detail and an optional [[Pill]], and, when the caller passes `onOpen`, a "⋯"
  * at its end that opens the row (usually into a [[Sheet]]) without ticking it. Rows are keyed by
  * `id`, so a change redraws only the rows that changed.
  *
  * {{{
  * Checklist(
  *   groups = items.signal.map(is => List(Checklist.Group(Some("Produce"), is.map(i => Checklist.Row(i.id, i.name, checked = i.done))))),
  *   onToggle = id => items.update(_.map(i => if i.id == id then i.copy(done = !i.done) else i)),
  *   onOpen = Some(id => editing.set(Some(id))),
  * )
  * }}}
  */
object Checklist:
  /** One thing on the list. `pillCls` adds classes to the pill (a colour per piece, say);
    * `canOpen` false hides the "⋯" on just this row.
    */
  final case class Row[Id](
    id: Id,
    name: String,
    detail: Option[String] = None,
    pill: Option[String] = None,
    checked: Boolean = false,
    pillCls: String = "",
    canOpen: Boolean = true,
  )

  /** Rows under one heading (or none). Groups are keyed by heading, so keep headings distinct. */
  final case class Group[Id](heading: Option[String], rows: List[Row[Id]])

  /** Where ticked rows go: they stay where they are, or fold away under "Completed (n)" at the
    * end of their group.
    */
  enum Ticked:
    case InPlace, Folded

  /** What's drawn for a group: the rows still to do, and those folded away (always empty when
    * ticked rows stay in place). Empty groups are left out.
    */
  final case class Shown[Id](heading: Option[String], open: List[Row[Id]], folded: List[Row[Id]])

  def arrange[Id](groups: List[Group[Id]], ticked: Ticked): List[Shown[Id]] =
    groups.filter(_.rows.nonEmpty).map { g =>
      ticked match
        case Ticked.InPlace => Shown(g.heading, g.rows, Nil)
        case Ticked.Folded =>
          val (done, open) = g.rows.partition(_.checked)
          Shown(g.heading, open, done)
    }

  /** `openLabel` names the "⋯" for screen readers, before the row's name ("Edit: Milk"). */
  def apply[Id](
    groups: Signal[List[Group[Id]]],
    onToggle: Id => Unit,
    onOpen: Option[Id => Unit] = None,
    ticked: Ticked = Ticked.InPlace,
    openLabel: String = "More",
    mods: Modifier[HtmlElement]*,
  ): HtmlElement =
    div(
      cls := "checklist",
      mods,
      children <-- groups.map(arrange(_, ticked)).split(_.heading.getOrElse("")) { (_, start, shown) =>
        val open   = shown.map(_.open)
        val folded = shown.map(_.folded)
        sectionTag(
          cls := "section checklist-group",
          start.heading.map(h => h2(h)),
          rows(open, onToggle, onOpen, openLabel),
          child.maybe <-- folded.map(_.nonEmpty).distinct.map { any =>
            Option.when(any)(detailsTag(
              cls := "checklist-completed",
              summaryTag(child.text <-- folded.map(rs => s"Completed (${rs.size})")),
              rows(folded, onToggle, onOpen, openLabel),
            ))
          },
        )
      },
    )

  private def rows[Id](rs: Signal[List[Row[Id]]], onToggle: Id => Unit, onOpen: Option[Id => Unit], openLabel: String): HtmlElement =
    div(
      cls := "checklist-rows",
      children <-- rs.split(_.id) { (id, _, row) => this.row(id, row, onToggle, onOpen, openLabel) },
    )

  private def row[Id](id: Id, row: Signal[Row[Id]], onToggle: Id => Unit, onOpen: Option[Id => Unit], openLabel: String): HtmlElement =
    div(
      cls := "checklist-row",
      cls("checklist-row--checked") <-- row.map(_.checked),
      // The label is the tap target for ticking; the ⋯ sits beside it, outside, so it never ticks.
      label(
        cls := "checklist-check",
        input(typ := "checkbox", checked <-- row.map(_.checked), onClick --> (_ => onToggle(id))),
        span(
          cls := "checklist-text",
          span(cls := "checklist-name", child.text <-- row.map(_.name)),
          child.maybe <-- row.map(r => r.pill.map((_, r.pillCls))).distinct.map(_.map((p, c) => span(cls := s"pill $c".trim, p))),
          child.maybe <-- row.map(_.detail.map(d => span(cls := "checklist-detail", d))),
        ),
      ),
      onOpen.map { open =>
        child.maybe <-- row.map(r => Option.when(r.canOpen)(r.name)).distinct.map(_.map(name =>
          button(typ := "button", cls := "checklist-open", aria.label := s"$openLabel: $name", "⋯", onClick --> (_ => open(id)))
        ))
      },
    )
