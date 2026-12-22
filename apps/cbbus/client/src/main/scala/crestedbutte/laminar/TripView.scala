package crestedbutte.laminar

import animus.*
import com.billding.platform.client.{Glide, TapOutside}
import com.billding.time.WallTime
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
      cls := "plan-layout",
      trip.keep(clock),
      div(
        cls := "trip-toolbar",
        display <-- showing.map(if _ then "flex" else "none"),
        button(cls := "button", "Use this trip now", onClick --> (_ => trip.useNow())),
        button(
          cls := "text-button", "Saved trips",
          display <-- trip.hasSaved.signal.map(if _ then "inline-flex" else "none"),
          onClick --> { _ => trip.browsing.set(true); trip.adding.set(true) },
        ),
      ),
      p(
        cls := "muted trip-date",
        display <-- showing.map(if _ then "block" else "none"),
        // With the clock, so it's no longer "Today" after midnight.
        child.text <-- clock.combineWith(trip.date.signal).map((_, date) => s"${if date == today() then "Today" else date} · Mountain Time"),
      ),
      child.maybe <-- trip.notice.signal.map(_.map(message => p(cls := "trip-notice", role := "status", message))),
      child.maybe <-- trip.undo.signal.map(_.map(_ =>
        button(cls := "text-button", "Undo last trip change", onClick --> (_ => trip.undoLast()))
      )),
      child.maybe <-- browsing.map(Option.when(_)(
        div(
          cls := "action-buttons-container centered",
          button(cls := "button button-fixed-width", "← Back", onClick --> { _ => trip.browsing.set(false); trip.adding.set(false) }),
        )
      )),
      rides(trip, browsing),
      div(cls := "add-new-route-section", child <-- addRide(trip, clock, db)),
      div(cls := "bottom-controls-wrapper", display <-- browsing.map(if _ then "none" else "block"), TripBar(trip)),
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
                  cls := "route-gap",
                  div(cls := "route-gap-indicator"),
                  span(
                    transition.width, cls := "time-at-stop",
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
        def choice(icon: String, title: String, detail: Signal[String], onTap: () => Unit): HtmlElement =
          button(
            cls := "button trip-action-button",
            div(
              cls := "trip-action-content",
              span(cls := "trip-action-icon", icon),
              div(cls := "trip-action-text", span(cls := "trip-action-title", title), span(cls := "trip-action-subtitle", child.text <-- detail)),
            ),
            onClick --> { _ => open.set(false); onTap() },
          )
        div(
          cls := "centered",
          div(
            cls := "trip-button-container",
            TapOutside(open.signal)(open.set(false)),
            button(
              cls := "button floating-center-button button-fixed-width",
              display <-- open.signal.map(if _ then "none" else "flex"),
              span("Add another ride"),
              onClick --> { _ => open.set(true); trip.locked.set(false) },
            ),
            div(
              cls := "expanded-buttons-column",
              display <-- open.signal.map(if _ then "flex" else "none"),
              choice("→", "Continue from last stop", ends.map(_.fold("")((_, last) => s"From ${last.end.l.name}")),
                () => pick(trip.plan.now().l.lastOption.map(_.end.l))),
              choice("↩", "Return to start", ends.map(_.fold("")((first, last) => s"${last.end.l.name} → ${first.start.l.name}")),
                () => trip.addReturn()),
              choice("+", "New ride", Val("Pick a new starting point"), () => pick(None)).amend(cls := "button-outlined"),
            ),
          ),
        )
    }
