package com.billding.platform.client

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import scala.scalajs.js

/** A card to answer by dragging it aside, with a finger or a mouse: past a third of its width and
  * let go, `left` or `right` runs, and it always springs back. OpenSpaces' votes.
  *
  * {{{ SwipeCard(card, left = Some(SwipeCard.Side("✗", () => no())), right = Some(SwipeCard.Side("♥", () => yes()))) }}}
  *
  * Links, buttons and fields inside keep their own touches, and so does anything marked
  * `data-no-swipe="true"`. `overLinks` is for a card that is itself a link (Feasts' recipes): a drag
  * that starts on one swipes, and a tap still follows it. With `teach`, a key to remember it by, the
  * card wiggles a couple of times when it's shown, until someone on this device has swiped one.
  *
  * Dragging can't be the only way to do it: keep a button for the same thing. Styled by platform.css;
  * `--swipe-left`/`--swipe-right` are what shows behind each side. To drag a row away for good, see
  * [[SwipeAway]].
  */
object SwipeCard:
  /** What dragging that way does, and the icon that grows behind the card meanwhile. */
  final case class Side(icon: String, run: () => Unit)

  /** Wiggles the card every few seconds while `on`, to show it can be dragged. */
  def hint(on: Signal[Boolean]): Modifier[HtmlElement] = cls("swipe-hint") <-- on

  private val Threshold = 0.35 // of the width, as in platform.css
  private val Own       = "input, textarea, select, button, label, [contenteditable='true'], [data-no-swipe='true']"

  def apply(content: HtmlElement, left: Option[Side] = None, right: Option[Side] = None, overLinks: Boolean = false, teach: String = ""): HtmlElement =
    val offset  = Var(0.0)
    val settles = Var(false) // springing back
    var from    = Option.empty[Double]
    var width   = 1.0
    var dragged = false // so letting go of a link doesn't follow it
    val own     = if overLinks then Own else s"$Own, a"

    def progress(px: Double) = px / (width * Threshold)

    def press(e: dom.Event, x: Double): Unit =
      dragged = false
      val theirs = e.target match
        case el: dom.Element => el.closest(own) != null
        case _               => false
      if !theirs && !settles.now() then
        from = Some(x)
        width = e.currentTarget.asInstanceOf[dom.Element].getBoundingClientRect().width.max(1)

    def drag(x: Double): Unit = from.foreach { start =>
      offset.set(x - start)
      if math.abs(x - start) > 10 then dragged = true
    }

    def springBack(): Unit = if from.isDefined then
      from = None
      settles.set(true)
      offset.set(0)
      js.timers.setTimeout(300)(settles.set(false)): Unit

    def release(): Unit =
      val p = if from.isDefined then progress(offset.now()) else 0.0
      springBack()
      (if p <= -1 then left else if p >= 1 then right else None).foreach { side =>
        if teach.nonEmpty then Storage.set(s"swiped:$teach", "yes")
        side.run()
      }

    /** What shows behind the card as it moves toward `side`. `sign` is that way: -1 left, 1 right. */
    def behind(side: Option[Side], name: String, sign: Int): Seq[HtmlElement] = side.toSeq.flatMap { s =>
      val toward = offset.signal.map(px => (progress(px) * sign).max(0).min(1))
      Seq(
        div(cls := s"swipe-behind swipe-behind--$name", opacity <-- toward,
          div(cls := "swipe-icon", transform <-- toward.map(p => s"scale($p)"), s.icon)),
        div(cls := s"swipe-mark swipe-mark--$name", opacity <-- toward.map(p => ((p - 0.7) / 0.3).max(0))),
      )
    }

    div(
      cls := "swipe-card",
      cls("swipe-hint swipe-hint--brief") := teach.nonEmpty && Storage.get(s"swiped:$teach").isEmpty,
      if overLinks then List(
        onDragStart.preventDefault --> (_ => ()), // the browser's own dragging of links
        onClick.useCapture --> (e => if dragged then { e.preventDefault(); e.stopPropagation() }),
      ) else emptyMod,
      behind(left, "left", -1),
      behind(right, "right", 1),
      div(
        cls := "swipe-content",
        cls("swipe-content--settling") <-- settles.signal,
        transform <-- offset.signal.map(px => s"translateX(${px}px)"),
        onTouchStart --> (e => press(e, e.touches(0).clientX)),
        onTouchMove --> { e =>
          drag(e.touches(0).clientX)
          if math.abs(offset.now()) > 10 && e.cancelable then e.preventDefault()
        },
        onTouchEnd --> (_ => release()),
        onTouchCancel --> (_ => springBack()), // the page scrolled instead
        onMouseDown --> (e => press(e, e.clientX)),
        windowEvents(_.onMouseMove) --> (e => drag(e.clientX)),
        windowEvents(_.onMouseUp) --> (_ => release()),
        content,
      ),
    )
