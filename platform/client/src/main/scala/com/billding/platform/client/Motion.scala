package com.billding.platform.client

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import scala.scalajs.js

/** Rows gliding to their new places when their order changes, rather than jumping.
  *
  * {{{ Glide(list.ref)(plan.update(moved)) }}}
  *
  * The rows are `container`'s children, and have to be the same elements before and after
  * (`split` keeps them).
  */
object Glide:
  def apply(container: dom.Element)(change: => Unit): Unit =
    def top(el: dom.Element) = el.getBoundingClientRect().top
    val before = container.children.toList.map(el => el -> top(el))
    change
    if !dom.window.matchMedia("(prefers-reduced-motion: reduce)").matches then
      dom.window.requestAnimationFrame { _ =>
        for (el, was) <- before if el.isConnected do
          val by = was - top(el)
          if math.abs(by) > 0.5 then
            el.asInstanceOf[js.Dynamic].animate(
              js.Array(js.Dynamic.literal(transform = s"translateY(${by}px)"), js.Dynamic.literal(transform = "none")),
              js.Dynamic.literal(duration = 450, easing = "cubic-bezier(0.2, 0.9, 0.3, 1)"),
            )
      }: Unit

/** Dragging a row sideways, either way, to be rid of it: let go past a third of its width (or 100
  * pixels) and `onAway` runs, short of that and it returns.
  *
  * {{{
  * val swipe = SwipeAway(() => remove(row), locked)
  * div(swipe, transform <-- swipe.offset.map(px => s"translateX(${px}px)"), …)
  * }}}
  *
  * For a list of rows, [[Checklist]] has swipes of its own.
  */
final class SwipeAway(onAway: () => Unit, locked: Signal[Boolean] = Val(false)) extends Modifier[HtmlElement]:
  private enum Way:
    case Undecided, Sideways, UpDown

  private val moved = Var(0.0)
  private var way   = Way.UpDown

  /** How far it's been dragged: pixels right, negative for left. */
  val offset: Signal[Double] = moved.signal

  /** Whether an up-or-down drag may go to something inside, such as a [[Wheel]]. */
  def upDown: Boolean = way == Way.UpDown

  override def apply(el: HtmlElement): Unit =
    var isLocked = false
    var (x, y)   = (0.0, 0.0)
    def width    = el.ref.clientWidth.toDouble
    def own(e: dom.TouchEvent)(f: => Unit): Unit = if way == Way.Sideways then { e.preventDefault(); e.stopPropagation(); f }
    el.amend(
      locked --> { l => isLocked = l },
      onTouchStart --> { e =>
        if !isLocked then { way = Way.Undecided; x = e.touches(0).clientX; y = e.touches(0).clientY }
      },
      onTouchMove --> { e =>
        if !isLocked then
          val (dx, dy) = (e.touches(0).clientX - x, e.touches(0).clientY - y)
          if way == Way.Undecided && math.hypot(dx, dy) > 8 then way = if math.abs(dx) > math.abs(dy) then Way.Sideways else Way.UpDown
          own(e)(moved.set(dx.max(-2 * width).min(2 * width)))
      },
      onTouchEnd --> { e =>
        if !isLocked then own(e)(if math.abs(moved.now()) >= math.max(100, width * 0.35) then onAway() else moved.set(0))
        way = Way.UpDown
      },
      onTouchCancel --> { _ => way = Way.UpDown; moved.set(0) },
    ): Unit

/** A small celebration: the element gives a little bounce and dots fly out of its middle, for half
  * a second. Say when with a signal, and set it back to `None` once it's over ([[Burst.Ms]]). The
  * element has to be positioned (`position: relative`), as a card is.
  *
  * {{{ div(cls := "card", Burst(voted.signal.map(if _ then Some(Burst.Warm) else None)), …) }}}
  *
  * `Burst.at(element)` sends out just the dots, from where the element is now: for one that's
  * clipped by its parent, or about to leave the page (call it before the change that removes it).
  * `Burst.finish(element)` is the bigger one, three along it, for the end of something longer.
  *
  * Both of those [[Pop]] too, in an app with [[Pop.setting]] in its Settings. The signal form is
  * silent, as the element may be drawn again part-way through: call `Burst.pop` when it starts.
  */
object Burst:
  enum Tone:
    case Warm, Grey
  export Tone.*

  val Ms = 450

  def apply(now: Signal[Option[Tone]]): Modifier[HtmlElement] =
    val tone = now.distinct
    List(
      cls("burst") <-- tone.map(_.isDefined),
      child.maybe <-- tone.map(_.map(t =>
        div(cls := "burst-dots", cls("burst-dots--grey") := t == Tone.Grey, aria.hidden := true, List.fill(6)(span()))
      )),
    )

  /** Dots from the middle of `el`, on a layer over the page that takes no taps and clears itself. */
  def at(el: dom.Element, tone: Tone = Tone.Warm): Unit =
    pop(tone)
    if !dom.window.matchMedia("(prefers-reduced-motion: reduce)").matches then
      val box = el.getBoundingClientRect()
      dotsAt(box.left + box.width / 2, box.top + box.height / 2, tone)

  /** Just the sound. */
  def pop(tone: Tone): Unit = Pop.play(tone)

  def finish(el: dom.Element): Unit =
    List(1.0, 1.2, 1.5).zipWithIndex.foreach((pitch, i) => js.timers.setTimeout(i * 140.0)(Pop.play(pitch = pitch)))
    if !dom.window.matchMedia("(prefers-reduced-motion: reduce)").matches then
      val box = el.getBoundingClientRect() // now: `el` may be gone by the later ones
      List(0.5, 0.15, 0.85).zipWithIndex.foreach((across, i) =>
        js.timers.setTimeout(i * 140.0)(dotsAt(box.left + box.width * across, box.top + box.height / 2, Tone.Warm)))

  private def dotsAt(x: Double, y: Double, tone: Tone): Unit =
    val dots = dom.document.createElement("div").asInstanceOf[dom.html.Element]
    dots.className = if tone == Tone.Grey then "burst-dots burst-dots--page burst-dots--grey" else "burst-dots burst-dots--page"
    dots.setAttribute("aria-hidden", "true")
    dots.style.left = s"${x}px"
    dots.style.top = s"${y}px"
    (1 to 6).foreach(_ => dots.appendChild(dom.document.createElement("span")))
    dom.document.body.appendChild(dots)
    js.timers.setTimeout(DotsMs)(dots.remove()): Unit

  /** How long the dots fly (platform.css's `burst-dot`). */
  private val DotsMs = 500

/** "This was heard": what they said fades in as two soft rings spread out from behind it and fade.
  * For something kept or answered where a [[Burst]] would be too cheerful. It plays when it's put on
  * the page, so use it only the first time that's shown. `Ripple.after` fades in what follows it.
  * Nothing waits for it: all of it can be tapped from the start.
  *
  * {{{ div(if justSaved then Ripple(h1(word)) else h1(word), p(Ripple.after, "What brought that on?")) }}}
  */
object Ripple:
  def apply(content: Modifier[HtmlElement]*): HtmlElement =
    div(cls := "ripple", div(cls := "ripple-rings", aria.hidden := true, span(), span()), div(cls := "ripple-content", content))

  val after: Modifier[HtmlElement] = cls := "ripple-after"
