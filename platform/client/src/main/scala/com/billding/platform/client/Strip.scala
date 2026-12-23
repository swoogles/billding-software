package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** A sideways row of small cards that scrolls under a thumb and snaps, keeping the current one in
  * the middle: the parts of something to step through (a song's sections, a day's slots, pages).
  * Build each card with `Strip.card`.
  */
object Strip:
  /** One card per item, kept as the items change (only what changed is redrawn, so the row never
    * loses its place); `key` says which item is which. Build each card with `Strip.card`.
    */
  def apply[A, K](label: String, items: Signal[List[A]], key: A => K, current: Signal[Int])(render: (K, Signal[A]) => HtmlElement): HtmlElement =
    div(cls := "strip", role := "list", aria.label := label,
      children <-- items.split(key)((k, _, a) => render(k, a)),
      inContext(el => current.changes.delay(0) --> { i =>
        Option(el.ref.children(i)).foreach { c =>
          val smooth = !dom.window.matchMedia("(prefers-reduced-motion: reduce)").matches
          c.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(inline = "center", block = "nearest",
            behavior = if smooth then "smooth" else "auto"))
        }
      }),
    )

  /** One card: `picture` on top (None draws it dashed with a +, for a part with nothing in it
    * yet), then its title and a small second line.
    */
  def card(title: String, detail: Signal[String], current: Signal[Boolean], picture: Signal[Option[Element]], pick: () => Unit): HtmlElement =
    val empty = picture.map(_.isEmpty)
    button(typ := "button", role := "listitem", cls := "strip-card", cls("current") <-- current, cls("empty") <-- empty,
      aria.label <-- empty.map(e => if e then s"$title, empty" else title),
      aria.current <-- current.map(c => if c then "true" else "false"),
      div(cls := "strip-picture", child <-- picture.map(_.getOrElse(span(cls := "strip-plus", "+")))),
      span(cls := "strip-title", title), span(cls := "strip-detail", child.text <-- detail),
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

  /** `forMs`: how long, when it isn't the usual. */
  def show(text: String, forMs: Int = ms): Unit =
    message.set(Some(text))
    dom.window.clearTimeout(timer)
    timer = dom.window.setTimeout(() => message.set(None), forMs)

  val view: HtmlElement = div(cls := "toast", role := "status", aria.live := "polite",
    cls("show") <-- message.signal.map(_.nonEmpty), child.text <-- message.signal.map(_.getOrElse("")))
