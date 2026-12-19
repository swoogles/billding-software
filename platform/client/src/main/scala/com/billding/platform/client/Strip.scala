package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** A sideways row of small cards that scrolls under a thumb and snaps, keeping the current one in
  * the middle: the parts of something to step through (a song's sections, a day's slots, pages).
  * Build each card with `Strip.card`.
  */
object Strip:
  def apply(label: String, cards: Signal[List[HtmlElement]], current: Signal[Int]): HtmlElement =
    div(cls := "strip", role := "list", aria.label := label,
      children <-- cards,
      inContext(el => current.changes.delay(0) --> { i =>
        Option(el.ref.children(i)).foreach { c =>
          val smooth = !dom.window.matchMedia("(prefers-reduced-motion: reduce)").matches
          c.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(inline = "center", block = "nearest",
            behavior = if smooth then "smooth" else "auto"))
        }
      }),
    )

  /** One card: `picture` on top, then its title and a small second line. `empty` draws it dashed,
    * for a part that has nothing in it yet.
    */
  def card(title: String, detail: String, current: Boolean, empty: Boolean, picture: Modifier[HtmlElement], pick: () => Unit): HtmlElement =
    button(typ := "button", role := "listitem", cls := "strip-card", cls("current") := current, cls("empty") := empty,
      aria.label := (if empty then s"$title, empty" else title), aria.current := (if current then "true" else "false"),
      div(cls := "strip-picture", if empty then span(cls := "strip-plus", "+") else picture),
      span(cls := "strip-title", title), span(cls := "strip-detail", detail),
      onClick --> (_ => pick()))

/** ‹ label ›: step through a list one at a time (a person, a day, a page). */
object Stepper:
  def apply(what: String, label: Signal[String], back: () => Unit, forward: () => Unit): HtmlElement =
    div(cls := "stepper",
      button(typ := "button", cls := "button stepper-arrow", aria.label := s"Previous $what", "‹", onClick --> (_ => back())),
      span(cls := "stepper-label", aria.live := "polite", child.text <-- label),
      button(typ := "button", cls := "button stepper-arrow", aria.label := s"Next $what", "›", onClick --> (_ => forward())),
    )

/** A short message that floats up for a moment and goes ("Copied", "Nothing to undo"). Put `view`
  * once on the page.
  */
final class Toast(ms: Int = 1600):
  private val message = Var(Option.empty[String])
  private var timer   = 0

  def show(text: String): Unit =
    message.set(Some(text))
    dom.window.clearTimeout(timer)
    timer = dom.window.setTimeout(() => message.set(None), ms)

  val view: HtmlElement = div(cls := "toast", role := "status", aria.live := "polite",
    cls("show") <-- message.signal.map(_.nonEmpty), child.text <-- message.signal.map(_.getOrElse("")))
