package crestedbutte.laminar

import com.billding.platform.client.{SwipeAway, Wheel}
import com.raquo.laminar.api.L.*
import crestedbutte.*

/** One ride: where from and to, and a wheel of the times it could go. */
object RideRow:
  /** What else can be done with one in a plan: swiped away, and moved a place up (-1) or down (1). */
  final case class Edits(remove: () => Unit, move: Int => Unit, canMove: Signal[(Boolean, Boolean)], locked: Signal[Boolean])

  /** How far a swipe goes before letting go deletes, as the row shows it. */
  private val Armed = 120.0

  // Once per visit, on the first ride shown: a nudge that peeks at what a swipe does.
  private var hinted = false

  /** Without `edits` it isn't in a plan (the MCP view): only the wheel. */
  def apply(ride: RouteSegment, onPick: RouteSegment => Unit, edits: Option[Edits] = None): HtmlElement =
    val locked = edits.fold(Val(false): Signal[Boolean])(_.locked)
    val swipe  = edits.map(e => SwipeAway(e.remove, e.locked))
    val hint   = edits.isDefined && !hinted
    if hint then hinted = true
    val (wheel, picked) = Wheel(ride.routeWithTimes.allRouteSegmentsWithSameStartAndStop(ride), Some(ride), locked, () => swipe.forall(_.upDown))(r =>
      s"${r.s.t.toDumbAmericanString}→${r.e.t.toDumbAmericanString}")
    div(
      cls := "plan-segments",
      swipe.map(s => deleteReveal(s.offset.map(math.abs), hint)),
      div(
        cls := "plan-segments_row",
        cls("plan-segments_row--peek") := hint,
        swipe.map(s => Seq[Modifier[HtmlElement]](s, transform <-- s.offset.map(px => s"translateX(${px}px)"))),
        div(
          cls := "plan-segments_left",
          div(s"${ride.start.l.name} → ${ride.end.l.name}"),
          picked --> onPick,
          wheel,
        ),
        edits.map(reorder),
      ),
    )

  /** Behind the row, shown as it slides. Its icon is at the edge, so it's seen before any color. */
  private def deleteReveal(by: Signal[Double], hint: Boolean): HtmlElement =
    div(
      cls := "plan-segments_delete-reveal",
      cls("plan-segments_delete-reveal--armed") <-- by.map(_ >= Armed),
      cls("plan-segments_delete-reveal--peek") := hint,
      opacity <-- by.map(px => (px / Armed).min(1)),
      span(cls := "delete-reveal_label", child.text <-- by.map(px => if px >= Armed then "Release to delete" else "Swipe to delete")),
      span(cls := "delete-reveal_icon", "🗑"),
    )

  private def reorder(edits: Edits): HtmlElement =
    def arrow(icon: String, by: Int, can: Signal[Boolean]) =
      button(cls := "reorder-btn", icon, disabled <-- can.map(!_), onClick.stopPropagation --> (_ => edits.move(by)))
    div(
      cls := "plan-segments_reorder",
      display <-- edits.locked.map(if _ then "none" else "flex"),
      arrow("▲", -1, edits.canMove.map(_._1)),
      arrow("▼", 1, edits.canMove.map(_._2)),
    )
