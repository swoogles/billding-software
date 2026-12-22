package crestedbutte.laminar

import animus.*
import com.billding.platform.client.{Actions, Button, Card, Text}
import com.jamesward.tailwind4s.tw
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
      child.maybe <-- problem.signal.map(_.map(message => Text.note(role := "alert", message))),
      // One after another, so each slides in.
      onMountCallback(_ => db.allSavedPlans().zipWithIndex.foreach((s, i) => setTimeout(i * 30.0)(shown.update(_ :+ s)))),
      h1("Load a saved trip"),
      child.maybe <-- shown.signal.map(trips => Option.when(trips.isEmpty && !db.hasSavedPlans)(
        Text.muted("No saved trips yet. Create a trip and save it to see it here.")
      )),
      div(
        children <-- shown.signal.splitTransition(_.id) { (_, saved, _, transition) =>
          // Its own element for the height, so the card's padding and border close up with it.
          div(
            transition.height,
            cls := tw"overflow-hidden",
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
    Card(
      div(
        cls := tw"flex items-center justify-between gap-2",
        h3(saved.displayName),
        Button.quiet("✕", cls := tw"min-h-11 min-w-11 no-underline!", aria.label := s"Delete ${saved.displayName}", onClick --> (_ => onDelete())),
      ),
      saved.plan.routeSegments.map(s =>
        div(
          cls := tw"mb-2",
          div(s"${s.start.l.name} → ${s.end.l.name}"),
          div(cls := "hint", s"${s.start.t.toDumbAmericanString} - ${s.end.t.toDumbAmericanString}"),
        )
      ),
      Actions(
        Button.primary("Use this trip now", onClick --> (_ => onUseNow())),
        Button("Load saved times", onClick --> (_ => onOpen())),
      ),
    )
