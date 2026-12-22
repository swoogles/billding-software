package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** Things to tick off, under headings: a to-do list, a shopping list. A tap anywhere on a row
  * ticks it (or unticks it); a ticked row is crossed out and dimmed, and ticking it sends out a
  * small [[Burst]] (only for the person who ticked it, not when the data changes). A row shows a name, an
  * optional line of detail and an optional [[Pill]], and, when the caller passes `onOpen`, a "⋯"
  * at its end that opens the row (usually into a [[Sheet]]) without ticking it. Rows are keyed by
  * `id`, so a change redraws only the rows that changed.
  *
  * Rows can also be swiped (off unless asked for): `swipeRight` and `swipeLeft` each name what a
  * swipe that way does: `Swipe.tick` and `Swipe.remove(delete)`, usually. While a row is dragged sideways its action shows
  * under it in colour, and letting go past [[Swipe.Threshold]] of the row's width does it; less
  * springs back. Only sideways drags are taken (`touch-action: pan-y`), so the page still scrolls.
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
    * `canOpen` false hides the "⋯" on just this row, and `canSwipeLeft` false leaves it without
    * the left swipe.
    */
  final case class Row[Id](
    id: Id,
    name: String,
    detail: Option[String] = None,
    pill: Option[String] = None,
    checked: Boolean = false,
    pillCls: String = "",
    canOpen: Boolean = true,
    canSwipeLeft: Boolean = true,
  )

  /** Rows under one heading (or none). Groups are keyed by heading, so keep headings distinct. */
  final case class Group[Id](heading: Option[String], rows: List[Row[Id]])

  /** What a swipe does: ticks the row as a tap would (`act` None) or something else. `label`
    * (given whether the row is ticked) shows under the row while it's dragged, `danger` colours it
    * as a delete rather than a tick.
    */
  final case class Swipe[Id](act: Option[Id => Unit], label: Boolean => String, danger: Boolean = false)

  object Swipe:
    def tick[Id]: Swipe[Id]                     = Swipe(None, checked => if checked then "Uncheck" else "✓ Check off")
    def remove[Id](act: Id => Unit): Swipe[Id] = Swipe(Some(act), _ => "Remove", danger = true)

    /** How far, as a share of the row's width, a swipe must go to count. */
    val Threshold = 0.35

    /** How far (px) a finger moves before it's a drag one way or the other. */
    val Slop = 8.0

    enum Way:
      case Right, Left

    /** Whether a drag of (dx, dy) so far is sideways (Some(true)), up and down (Some(false)), or
      * too small to tell yet (None). Sideways only when it's more across than down.
      */
    def sideways(dx: Double, dy: Double): Option[Boolean] =
      if math.abs(dx) < Slop && math.abs(dy) < Slop then None else Some(math.abs(dx) > math.abs(dy))

    /** Where the row is drawn for a drag of `dx`: not past its width, and not at all a way with
      * no action.
      */
    def offset(dx: Double, width: Double, right: Boolean, left: Boolean): Double =
      if dx > 0 && right then math.min(dx, width)
      else if dx < 0 && left then math.max(dx, -width)
      else 0.0

    /** Past the threshold, the swipe that's done on letting go. */
    def outcome(dx: Double, width: Double, right: Boolean, left: Boolean): Option[Way] =
      val shown = offset(dx, width, right, left)
      if width <= 0 || math.abs(shown) < Threshold * width then None
      else if shown > 0 then Some(Way.Right)
      else Some(Way.Left)

  /** Where ticked rows go: they stay where they are, fold away under "Completed (n)" at the end
    * of their group, or leave their groups for one group of their own at the very end, headed
    * `heading` (keep that distinct from the groups' own headings).
    */
  enum Ticked:
    case InPlace, Folded
    case AtEnd(heading: String)

  /** What's drawn for a group: the rows still to do, and those folded away (always empty when
    * ticked rows stay in place). Empty groups are left out.
    */
  final case class Shown[Id](heading: Option[String], open: List[Row[Id]], folded: List[Row[Id]])

  def arrange[Id](groups: List[Group[Id]], ticked: Ticked): List[Shown[Id]] =
    val some = groups.filter(_.rows.nonEmpty)
    ticked match
      case Ticked.InPlace => some.map(g => Shown(g.heading, g.rows, Nil))
      case Ticked.Folded =>
        some.map { g =>
          val (done, open) = g.rows.partition(_.checked)
          Shown(g.heading, open, done)
        }
      case Ticked.AtEnd(heading) =>
        val open = some.map(g => Shown(g.heading, g.rows.filterNot(_.checked), Nil))
        (open :+ Shown(Some(heading), some.flatMap(_.rows.filter(_.checked)), Nil)).filter(_.open.nonEmpty)

  /** `openLabel` names the "⋯" for screen readers, before the row's name ("Edit: Milk").
    * `foldedLabel` names the folded rows ("Completed (2)"). A group headed "" shows no heading.
    */
  def apply[Id](
    groups: Signal[List[Group[Id]]],
    onToggle: Id => Unit,
    onOpen: Option[Id => Unit] = None,
    ticked: Ticked = Ticked.InPlace,
    openLabel: String = "More",
    swipeRight: Option[Swipe[Id]] = None,
    swipeLeft: Option[Swipe[Id]] = None,
    foldedLabel: String = "Completed",
    mods: Modifier[HtmlElement]*,
  ): HtmlElement =
    val how = How(onToggle, onOpen, openLabel, swipeRight, swipeLeft)
    div(
      cls := "checklist",
      mods,
      children <-- groups.map(arrange(_, ticked)).split(_.heading.getOrElse("")) { (_, start, shown) =>
        val open   = shown.map(_.open)
        val folded = shown.map(_.folded)
        sectionTag(
          cls := "section checklist-group",
          start.heading.filter(_.nonEmpty).map(h => h2(h)),
          rows(open, how),
          child.maybe <-- folded.map(_.nonEmpty).distinct.map { any =>
            Option.when(any)(detailsTag(
              cls := "checklist-completed",
              summaryTag(child.text <-- folded.map(rs => s"$foldedLabel (${rs.size})")),
              rows(folded, how),
            ))
          },
        )
      },
    )

  private final case class How[Id](
    onToggle: Id => Unit, onOpen: Option[Id => Unit], openLabel: String, right: Option[Swipe[Id]], left: Option[Swipe[Id]],
  ):
    def swipes: Boolean = right.isDefined || left.isDefined

    /** A tap or a swipe that ticks. The burst comes first: the change may move the row away. */
    def tick(row: Row[Id], box: dom.Element): Unit =
      if !row.checked then Burst.at(box)
      onToggle(row.id)

  private def rows[Id](rs: Signal[List[Row[Id]]], how: How[Id]): HtmlElement =
    div(
      cls := "checklist-rows",
      children <-- rs.split(_.id) { (id, _, row) => this.row(id, row, how) },
    )

  private def row[Id](id: Id, row: Signal[Row[Id]], how: How[Id]): HtmlElement =
    val content = rowContent(id, row, how)
    if !how.swipes then div(cls := "checklist-row", cls("checklist-row--checked") <-- row.map(_.checked), content)
    else
      val slide = div(cls := "checklist-slide", content)
      div(
        cls := "checklist-row checklist-row--swipe",
        cls("checklist-row--checked") <-- row.map(_.checked),
        div(
          cls := "checklist-reveal", aria.hidden := true,
          how.right.map(s => span(cls := "checklist-reveal-right", cls("checklist-reveal--danger") := s.danger, child.text <-- row.map(r => s.label(r.checked)))),
          how.left.map(s => span(cls := "checklist-reveal-left", cls("checklist-reveal--danger") := s.danger, child.text <-- row.map(r => s.label(r.checked)))),
        ),
        slide,
        onMountCallback { ctx =>
          val now = row.observe(using ctx.owner)
          dragging(ctx.thisNode.ref, slide.ref, () => now.now(), how)
        },
      )

  /** Follows one pointer across a row: sideways drags move it, letting go past the threshold
    * does the swipe's action, and the click that ends a drag doesn't tick the row.
    */
  private def dragging[Id](rowEl: dom.html.Element, slide: dom.html.Element, row: () => Row[Id], how: How[Id]): Unit =
    var pointer = Option.empty[Double]
    var startX  = 0.0
    var startY  = 0.0
    var decided = Option.empty[Boolean]
    var lastDx  = 0.0
    var swallow = false
    def width   = rowEl.getBoundingClientRect().width
    def left    = how.left.filter(_ => row().canSwipeLeft)
    def place(dx: Double, animate: Boolean): Unit =
      slide.style.transition = if animate then "transform 160ms ease-out" else "none"
      slide.style.transform = if dx == 0 then "" else s"translateX(${dx}px)"
      rowEl.setAttribute("data-swipe", if dx > 0 then "right" else if dx < 0 then "left" else "")
    def end(cancelled: Boolean): Unit =
      if decided.contains(true) then
        swallow = true
        js.timers.setTimeout(0) { swallow = false } // only the click this drag makes
        val w = width
        Swipe.outcome(lastDx, w, how.right.isDefined, left.isDefined).filterNot(_ => cancelled) match
          case Some(way) =>
            place(if way == Swipe.Way.Right then w else -w, animate = true)
            js.timers.setTimeout(160) {
              place(0, animate = false)
              rowEl.removeAttribute("data-armed")
              (if way == Swipe.Way.Right then how.right else left).foreach(_.act match
                case Some(act) => act(row().id)
                case None      => how.tick(row(), rowEl.querySelector("input"))
              )
            }
          case None =>
            place(0, animate = true)
            rowEl.removeAttribute("data-armed")
      pointer = None
      decided = None
      lastDx = 0
    rowEl.addEventListener("pointerdown", (e: dom.PointerEvent) =>
      if pointer.isEmpty && e.isPrimary && e.button == 0 then
        pointer = Some(e.pointerId.toDouble)
        startX = e.clientX; startY = e.clientY
        decided = None; lastDx = 0
    )
    rowEl.addEventListener("pointermove", (e: dom.PointerEvent) =>
      if pointer.contains(e.pointerId.toDouble) then
        val (dx, dy) = (e.clientX - startX, e.clientY - startY)
        if decided.isEmpty then
          decided = Swipe.sideways(dx, dy)
          if decided.contains(true) then scala.util.Try(rowEl.setPointerCapture(e.pointerId))
          if decided.contains(false) then { pointer = None; decided = None } // a scroll: the page has it
        if decided.contains(true) then
          e.preventDefault()
          val w = width
          lastDx = Swipe.offset(dx, w, how.right.isDefined, left.isDefined)
          place(lastDx, animate = false)
          if Swipe.outcome(dx, w, how.right.isDefined, left.isDefined).isDefined then rowEl.setAttribute("data-armed", "")
          else rowEl.removeAttribute("data-armed")
    )
    rowEl.addEventListener("pointerup", (e: dom.PointerEvent) => if pointer.contains(e.pointerId.toDouble) then end(cancelled = false))
    rowEl.addEventListener("pointercancel", (e: dom.PointerEvent) => if pointer.contains(e.pointerId.toDouble) then end(cancelled = true))
    // The click a drag ends with would tick the row: stop it before the label sees it.
    rowEl.addEventListener("click", (e: dom.MouseEvent) => if swallow then { e.preventDefault(); e.stopPropagation() }, useCapture = true)

  private def rowContent[Id](id: Id, row: Signal[Row[Id]], how: How[Id]): Modifier[HtmlElement] =
    import how.{onOpen, openLabel}
    List[Modifier[HtmlElement]](
      // The label is the tap target for ticking; the ⋯ sits beside it, outside, so it never ticks.
      label(
        cls := "checklist-check",
        input(typ := "checkbox", checked <-- row.map(_.checked),
          inContext(box => onClick.compose(_.sample(row)) --> (r => how.tick(r, box.ref)))),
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
      }.getOrElse(emptyMod),
    )
