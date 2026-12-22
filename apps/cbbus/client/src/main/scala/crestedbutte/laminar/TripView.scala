package crestedbutte.laminar

import animus.*
import com.billding.platform.client.{Button, Glide, Menu, Text}
import com.billding.time.WallTime
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.*
import crestedbutte.*
import crestedbutte.pwa.Persistence
import org.scalajs.dom

/** The trip on screen: its rides in order with the waits between, adding another, and the bar along
  * the bottom.
  */
object TripView:
  def apply(clock: Signal[WallTime], db: Persistence, today: () => String): HtmlElement =
    val trip     = Trip(db, today)
    val browsing = trip.browsing.signal
    val showing  = browsing.combineWith(trip.isEmpty).map(!_ && !_)
    div(
      cls := tw"pb-40", // clear of the bar along the bottom
      trip.keep(clock),
      div(
        cls := tw"my-2 flex-wrap items-center justify-between gap-2",
        display <-- showing.map(if _ then "flex" else "none"),
        Button.primary("Use this trip now", onClick --> (_ => trip.useNow())),
        Button.quiet(
          "Saved trips", cls := tw"min-h-11",
          display <-- trip.hasSaved.signal.map(if _ then "inline-flex" else "none"),
          onClick --> { _ => trip.browsing.set(true); trip.adding.set(true) },
        ),
      ),
      Text.hint(
        cls := tw"mb-2!",
        display <-- showing.map(if _ then "block" else "none"),
        // With the clock, so it's no longer "Today" after midnight.
        child.text <-- clock.combineWith(trip.date.signal).map((_, date) => s"${if date == today() then "Today" else date} · Mountain Time"),
      ),
      child.maybe <-- trip.notice.signal.map(_.map(message => Text.note(role := "status", message))),
      child.maybe <-- trip.undo.signal.map(_.map(_ =>
        Button.quiet("Undo last trip change", cls := tw"min-h-11", onClick --> (_ => trip.undoLast()))
      )),
      child.maybe <-- browsing.map(Option.when(_)(
        Button.quiet("← Back", cls := tw"min-h-11", onClick --> { _ => trip.browsing.set(false); trip.adding.set(false) })
      )),
      rides(trip, browsing),
      div(child <-- addRide(trip, clock, db)),
      div(cls := tw"fixed inset-x-0 bottom-0 z-20 border-0 border-t border-(--line) bg-(--bg) pb-(--safe-bottom)", display <-- browsing.map(if _ then "none" else "block"), TripBar(trip)),
    )

  private def rides(trip: Trip, browsing: Signal[Boolean]): HtmlElement =
    div(
      display <-- browsing.map(if _ then "none" else "block"),
      inContext { list =>
        children <-- trip.plan.signal.map(_.routePieces).splitTransition(_.id) { (_, _, piece, transition) =>
          div(
            // On this outer element, which stays when the ride inside is redrawn at another time.
            transition.height,
            child <-- piece.map {
              case gap: RouteGap =>
                div(
                  cls := "route-gap muted", cls := tw"py-2 text-center",
                  span(
                    transition.width,
                    if gap.endTime.isBefore(gap.start) then "Next Day" else gap.endTime.between(gap.start).humanFriendly,
                  ),
                )
              case ride: RouteSegment =>
                RideRow(ride, trip.retime, Some(RideRow.Edits(
                  remove = () => trip.remove(ride),
                  move = by => Glide(list.ref)(trip.move(ride.id, by)),
                  canMove = trip.plan.signal.map { p =>
                    val at = p.routeSegments.indexWhere(_.id == ride.id)
                    (at > 0, at >= 0 && at < p.routeSegments.size - 1)
                  },
                  locked = trip.locked.signal,
                )))
            },
          )
        }
      },
    )

  /** "Add another ride" and its choices, or picking the stops of one. */
  private def addRide(trip: Trip, clock: Signal[WallTime], db: Persistence): Signal[HtmlElement] =
    var from = Option.empty[Location] // where the next one picked starts
    def pick(start: Option[Location]): Unit = { from = start; trip.adding.set(true) }
    trip.adding.signal.map {
      case true =>
        val start = from
        from = None
        div(child <-- trip.browsing.signal.map {
          case true  => SavedTrips(trip, db)
          case false =>
            StopPicker(CompleteStopList.values, db, start, clock, trip.reaches,
              (a, b) => if trip.add(a, b) then { db.rememberStop(a); db.rememberStop(b) },
              trip.hasSaved.signal, () => trip.browsing.set(true), () => trip.adding.set(false), trip.plan.now().l.nonEmpty)
        })
      case false =>
        val open = Var(false)
        val ends = trip.plan.signal.map(p => p.l.headOption.zip(p.l.lastOption))
        div(
          cls := tw"mt-3 text-center",
          Menu("Add another ride", open, ends.map(_.toSeq.flatMap((first, last) => Seq(
            Menu.Item("→", "Continue from last stop", () => pick(Some(last.end.l)), s"From ${last.end.l.name}"),
            Menu.Item("↩", "Return to start", () => trip.addReturn(), s"${last.end.l.name} → ${first.start.l.name}"),
            Menu.Item("+", "New ride", () => pick(None), "Pick a new starting point"),
          )))),
          Button("Add another ride", cls := "floating-center-button", onClick --> { _ => open.set(true); trip.locked.set(false) }),
        )
    }
