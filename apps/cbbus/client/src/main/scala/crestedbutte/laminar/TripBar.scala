package crestedbutte.laminar

import com.billding.platform.client.{Button, FootBar, Menu, Pwa, Share}
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.*
import crestedbutte.*
import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global

/** The bar along the bottom: the trip's name (a tap saves one that isn't yet) and "Trip options",
  * with a row above it for naming one while it's saved or edited.
  */
object TripBar:
  def apply(trip: Trip, hidden: Signal[Boolean]): HtmlElement =
    val menuOpen = Var(false)
    val naming   = Var(false) // a new trip, about to be saved
    FootBar(
      display <-- trip.isEmpty.combineWith(trip.hasSaved.signal, hidden).map((empty, saved, hide) => if hide || (empty && !saved) then "none" else "flex"),
      Menu("Trip options", menuOpen, options(trip, naming)),
      div(
        cls := tw"flex min-w-0 flex-1 flex-col gap-2",
        child.maybe <-- naming.signal.combineWith(trip.saved.signal, trip.locked.signal).map {
          case (true, _, _) =>
            Some(nameRow(Trip.suggestedName, "", "✕", name => if trip.saveAs(name) then naming.set(false), () => naming.set(false)))
          case (_, Some(s), false) =>
            Some(nameRow("Trip name", s.name.getOrElse(""), "Discard",
              name => if trip.saveChanges(name) then trip.locked.set(true), () => trip.discardChanges()))
          case _ => None
        },
        div(
          cls := tw"flex items-center gap-3",
          div(
            cls := tw"flex min-w-0 flex-1 items-center gap-2",
            child <-- trip.label.combineWith(trip.saved.signal, trip.isEmpty).map { (name, saved, empty) =>
              if saved.isEmpty && !empty then
                Button.quiet(cls := "bottom-bar-name bottom-bar-name--tappable", cls := tw"min-h-11 truncate text-base! font-semibold!", title := "Tap to save this trip", name,
                  onClick.stopPropagation --> (_ => naming.set(true)))
              else span(cls := "bottom-bar-name", cls := tw"truncate font-semibold", name)
            },
            child.maybe <-- trip.dirty.map(Option.when(_)(span(title := "Not saved yet", cls := tw"text-2xl leading-none text-(--accent)", "•"))),
          ),
          Button.primary("Trip options", cls := "bottom-bar-menu-btn", onClick --> (_ => menuOpen.set(true))),
        ),
      ),
    )

  private def nameRow(hint: String, name: String, cancel: String, save: String => Unit, onCancel: () => Unit): HtmlElement =
    val draft = Var(name)
    div(
      cls := tw"flex items-center gap-2",
      input(
        cls := "bottom-bar-name-input", cls := tw"flex-1 min-w-0", typ := "text", placeholder := hint, defaultValue := name, maxLength := (if name.isEmpty then 20 else 30),
        onInput.mapToValue --> draft,
        onKeyDown.map(_.key) --> {
          case "Enter"  => save(draft.now())
          case "Escape" => onCancel()
          case _        => ()
        },
      ),
      Button.primary("Save", cls := "bottom-bar-save-btn", onClick --> (_ => save(draft.now()))),
      Button(cancel, onClick --> (_ => onCancel())),
    )

  private def options(trip: Trip, naming: Var[Boolean]): Signal[Seq[Menu.Item]] =
    Signal.combine(trip.plan.signal, trip.saved.signal, trip.locked.signal, trip.dirty, trip.hasSaved.signal).map { (plan, saved, locked, dirty, hasSaved) =>
      val rides = plan.l.nonEmpty
      def when(shown: Boolean)(icon: String, label: String)(f: => Unit) = Option.when(shown)(Menu.Item(icon, label, () => f))
      Seq(
        when(rides && locked)("✏️", "Edit times")(trip.locked.set(false)),
        when(rides && dirty)("💾", "Save changes")(trip.saveChanges(): Unit),
        when(rides && saved.isEmpty)("💾", "Save trip")(naming.set(true)),
        when(rides)("📝", "Share as text")(Share("Bus Schedule", text = plan.plainTextRepresentation): Unit),
        when(rides)("🔗", "Share link")(Share("Bus Schedule", url = s"${dom.window.location.origin}/?plan=${UrlEncoding.encode(plan)}"): Unit),
        when(rides && DepartureAlert.isSupported)("🔔", "Set departure alert")(
          Pwa.Notifications.allow().foreach(if _ then DepartureAlert.show(plan))
        ),
        when(rides)("➕", "New trip")(trip.startNew()),
        when(hasSaved)("📂", "Load saved trip") { trip.browsing.set(true); trip.adding.set(true) },
        when(rides && saved.isDefined)("🗑️", "Delete trip")(saved.foreach(trip.delete)),
      ).flatten
    }
