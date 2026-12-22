package com.billding.platform.client

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import scala.scalajs.js

/** A picker that turns like a wheel, with what's picked in the middle of three rows: drag or flick
  * it, or tap a row (styled by platform.css). cb-bus's departure times.
  *
  * {{{
  * val (wheel, picked) = Wheel(times, start = Some(noon))(t => div(t.toString))
  * }}}
  *
  * Within something that takes sideways drags itself (see [[SwipeAway]]), `mayDrag` says when a
  * vertical drag is the wheel's.
  */
object Wheel:
  private val RowHeight = 60.0 // as in platform.css
  /** A press that moves less than this is a tap. */
  private val Slop = 8.0

  /** `items` can't be empty. */
  def apply[A](items: Seq[A], start: Option[A] = None, locked: Signal[Boolean] = Val(false), mayDrag: () => Boolean = () => true)(
      row: A => Modifier[HtmlElement]): (HtmlElement, Signal[A]) =
    val last     = items.length - 1
    val index    = Var(start.map(items.indexOf(_)).filter(_ >= 0).getOrElse(0))
    val position = Var(index.now() * RowHeight)
    val dragging = Var(false)
    var isLocked = false
    var velocity = 0.0 // pixels a frame
    var frame    = 0
    var from     = (0.0, 0.0)
    var at       = (0.0, 0.0) // where the finger was last, and when

    def clamp(p: Double): Double = p.max(0).min(last * RowHeight)
    def stop(): Unit = { dom.window.cancelAnimationFrame(frame); velocity = 0 }

    def settleOn(i: Int): Unit =
      stop()
      val to = i.max(0).min(last)
      position.set(to * RowHeight)
      index.set(to)

    def coast(): Unit =
      val moving = math.abs(velocity) > 0.5 && !dragging.now()
      if moving then position.set(clamp(position.now() + velocity))
      velocity *= 0.95
      if moving && math.abs(velocity) >= 2 then frame = dom.window.requestAnimationFrame(_ => coast())
      else settleOn(math.round(position.now() / RowHeight).toInt)

    def press(x: Double, y: Double): Unit =
      stop()
      dragging.set(true)
      from = (x, y); at = (y, dom.window.performance.now())

    def drag(y: Double): Unit =
      val now = dom.window.performance.now()
      val by  = at._1 - y
      if now > at._2 then velocity = by / (now - at._2) * 16
      position.set(clamp(position.now() + by))
      at = (y, now)

    /** Taps count even where a drag can't, such as inside an AI chat that scrolls by itself. */
    def release(x: Double, y: Double, wheel: dom.Element): Unit =
      dragging.set(false)
      if math.hypot(x - from._1, y - from._2) >= Slop then { if mayDrag() then coast() } // else the drag was someone else's
      else
        val slot = math.floor((y - wheel.getBoundingClientRect().top) / RowHeight).max(0).min(2).toInt
        val tapped = index.now() + slot - 1
        settleOn(if items.indices.contains(tapped) then tapped else index.now())

    def on[E <: dom.Event](e: E)(f: => Unit): Unit = if !isLocked then f

    val wheel = div(
      cls := "wheel",
      locked --> { l => isLocked = l },
      cls("wheel--locked") <-- locked,
      onUnmountCallback(_ => stop()),
      div(cls := "wheel-picked"),
      div(
        cls := "wheel-window",
        div(
          transform <-- position.signal.map(p => s"translateY(${RowHeight - p}px)"),
          transition <-- dragging.signal.map(if _ then "none" else "transform 0.2s ease-out"),
          items.map(i => div(cls := "wheel-row", row(i))),
        ),
      ),
      inContext { el =>
        Seq[Modifier[HtmlElement]](
          onMouseDown --> (e => on(e)(press(e.clientX, e.clientY))),
          onMouseMove --> (e => on(e)(if dragging.now() then drag(e.clientY))),
          onMouseUp --> (e => on(e)(if dragging.now() then release(e.clientX, e.clientY, el.ref))),
          onMouseLeave --> (e => on(e)(if dragging.now() then { dragging.set(false); coast() })),
          onTouchStart --> (e => on(e) { if mayDrag() then e.preventDefault(); press(e.touches(0).clientX, e.touches(0).clientY) }),
          onTouchMove --> (e => on(e)(if mayDrag() && dragging.now() then { e.preventDefault(); drag(e.touches(0).clientY) })),
          onTouchEnd --> (e => on(e)(if dragging.now() then {
            e.preventDefault()
            release(e.changedTouches(0).clientX, e.changedTouches(0).clientY, el.ref)
          })),
        )
      },
    )
    (wheel, index.signal.distinct.map(items(_)))
