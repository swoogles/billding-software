package crestedbutte.laminar

import animus.*
import com.raquo.laminar.api.L.*
import crestedbutte.*
import crestedbutte.pwa.Persistence

import scala.scalajs.js.timers.setTimeout

/** The trips saved on this device, to open or delete. */
object SavedTrips:
  def apply(trip: Trip, db: Persistence): HtmlElement =
    val shown   = Var(Seq.empty[SavedPlan])
    val problem = Var(Option.empty[String])
    div(
      cls := "saved-trips-selector",
      child.maybe <-- problem.signal.map(_.map(message => p(role := "alert", cls := "trip-notice", message))),
      // One after another, so each slides in.
      onMountCallback(_ => db.allSavedPlans().zipWithIndex.foreach((s, i) => setTimeout(i * 30.0)(shown.update(_ :+ s)))),
      h2("Load a saved trip"),
      child.maybe <-- shown.signal.map(trips => Option.when(trips.isEmpty && !db.hasSavedPlans)(
        div(cls := "no-saved-trips", p("No saved trips yet."), p("Create a trip and save it to see it here."))
      )),
      div(
        children <-- shown.signal.splitTransition(_.id) { (_, saved, _, transition) =>
          // Its own element for the height, so the card's padding and border close up with it.
          div(
            transition.height,
            cls := "saved-trip-card-wrapper",
            card(
              saved,
              onDelete = () => { trip.delete(saved); shown.update(_.filterNot(_.id == saved.id)) },
              onUseNow = () => trip.openNow(saved).left.foreach(why => problem.set(Some(why))),
              onOpen = () => trip.open(saved),
            ),
          )
        },
      ),
    )

  private def card(saved: SavedPlan, onDelete: () => Unit, onUseNow: () => Unit, onOpen: () => Unit): HtmlElement =
    div(
      cls := "saved-trip-card",
      div(
        cls := "saved-trip-card-header",
        span(cls := "saved-trip-name", saved.displayName),
        button(cls := "saved-trip-delete", aria.label := s"Delete ${saved.displayName}", "✕", onClick --> (_ => onDelete())),
      ),
      div(
        cls := "saved-trip-segments",
        saved.plan.routeSegments.map(s =>
          div(
            cls := "saved-trip-segment",
            span(cls := "saved-trip-segment-route", s"${s.start.l.name} → ${s.end.l.name}"),
            span(cls := "saved-trip-segment-times", s"${s.start.t.toDumbAmericanString} - ${s.end.t.toDumbAmericanString}"),
          )
        ),
      ),
      button(cls := "button primary-action", "Use this trip now", onClick --> (_ => onUseNow())),
      button(cls := "button saved-trip-load-button", "Load saved times", onClick --> (_ => onOpen())),
    )
