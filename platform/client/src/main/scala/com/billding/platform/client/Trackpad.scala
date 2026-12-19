package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** A pad under a picture that moves whatever is picked, like a laptop's trackpad: a finger slides
  * anywhere on it and the thing follows by the same relative amount, so nothing small has to be
  * hit or dragged on a phone. It works in the caller's own units (stage squares, metres, grid
  * cells): a slide across the whole pad moves `Feel.unitsPerWidth` of them, a fast swipe goes
  * further, and every move lands on a multiple of `Feel.step`. A quick tap near an edge nudges one
  * step that way. It knows nothing about what moves; `start` decides.
  *
  * {{{
  * Trackpad(() => feel, () => Option.when(picked.nonEmpty)(new Trackpad.Drag {
  *   val limits = Trackpad.Limits(-3, 3, -2, 2)
  *   def moved(x: Double, y: Double) = preview(x, y)   // offsets from where the finger landed
  *   def done(x: Double, y: Double)  = commit(x, y)    // snapped; (0, 0) when nothing moved
  * }), onRefused = () => toast("Pick something first"))
  * }}}
  */
object Trackpad:
  /** How the pad feels. `edge`: how much of the pad, from each side, counts as that side for a nudge. */
  final case class Feel(unitsPerWidth: Double = 8, boost: Boolean = true, step: Double = 0.5,
      snapWhileSliding: Boolean = true, buzz: Boolean = true, edge: Double = 0.25)

  /** How far the picked things may move from where they started: `left` and `up` are zero or
    * less, `right` and `down` zero or more (y grows downward, as on the screen).
    */
  final case class Limits(left: Double, right: Double, up: Double, down: Double):
    def clampX(x: Double): Double = math.min(right, math.max(left, x))
    def clampY(y: Double): Double = math.min(down, math.max(up, y))

  object Limits:
    val None: Limits = Limits(Double.NegativeInfinity, Double.PositiveInfinity, Double.NegativeInfinity, Double.PositiveInfinity)

  /** One gesture, from finger down to finger up. Offsets are from where things were at the start. */
  trait Drag:
    def limits: Limits
    def moved(x: Double, y: Double): Unit
    def done(x: Double, y: Double): Unit

  /** The arithmetic of one slide, apart from the page so it can be tested: pixels in, units out. */
  final class Glide(feel: Feel, padWidth: Double, limits: Limits):
    private var x = 0.0
    private var y = 0.0

    def snap(v: Double): Double = if feel.step > 0 then math.round(v / feel.step) * feel.step else v

    /** The finger moved `dx`, `dy` pixels over `ms` milliseconds. */
    def slide(dx: Double, dy: Double, ms: Double): Unit =
      val rate  = feel.unitsPerWidth / math.max(1.0, padWidth)
      val boost = if feel.boost then 1 + math.min(2.5, math.hypot(dx, dy) / math.max(1.0, ms) * 1.2) else 1.0
      x = limits.clampX(x + dx * rate * boost)
      y = limits.clampY(y + dy * rate * boost)

    /** Where to draw things now. */
    def shown: (Double, Double) = if feel.snapWhileSliding then snapped else (x, y)

    /** Where things land if the finger lifts now. */
    def snapped: (Double, Double) = (limits.clampX(snap(x)), limits.clampY(snap(y)))

  /** A tap at `fx`, `fy` (0–1 across and down the pad): one step toward the nearest edge, if it
    * landed near one.
    */
  def nudge(feel: Feel, fx: Double, fy: Double, limits: Limits): Option[(Double, Double)] =
    List((fx, -feel.step, 0.0), (1 - fx, feel.step, 0.0), (fy, 0.0, -feel.step), (1 - fy, 0.0, feel.step))
      .filter(_._1 < feel.edge).minByOption(_._1)
      .map((_, x, y) => (limits.clampX(x), limits.clampY(y)))

  private def buzz(feel: Feel, ms: Int): Unit =
    if feel.buzz then
      val nav = dom.window.navigator.asInstanceOf[js.Dynamic]
      if !js.isUndefined(nav.vibrate) then scala.util.Try(nav.vibrate(ms)): Unit

  /** The pad. `onRefused` runs when a finger lands and `start` gives nothing to move. Anything in
    * `mods` goes inside it, such as a hint.
    */
  def apply(feel: () => Feel, start: () => Option[Drag], onRefused: () => Unit = () => (), mods: Modifier[HtmlElement]*): HtmlElement =
    final case class Live(id: Double, drag: Drag, glide: Glide, fromX: Double, fromY: Double, var x: Double, var y: Double,
        var t: Double, var last: (Double, Double))
    var live   = Option.empty[Live]
    val active = Var(false)
    def finish(e: dom.PointerEvent, el: dom.Element): Unit = live.filter(_.id == e.pointerId).foreach { l =>
      live = scala.None; active.set(false)
      val f = feel()
      val tapped = math.hypot(e.clientX - l.fromX, e.clientY - l.fromY) < 10
      val r = el.getBoundingClientRect()
      val (x, y) =
        if tapped then nudge(f, (e.clientX - r.left) / r.width, (e.clientY - r.top) / r.height, l.drag.limits)
          .map { n => buzz(f, 10); n }.getOrElse((0.0, 0.0))
        else l.glide.snapped
      l.drag.done(x, y)
    }
    div(cls := "trackpad", cls("live") <-- active.signal, role := "application",
      aria.label := "Trackpad: slide to move what's picked, tap an edge to nudge it",
      span(cls := "trackpad-edge left", "‹"), span(cls := "trackpad-edge right", "›"),
      span(cls := "trackpad-edge up", "˄"), span(cls := "trackpad-edge down", "˅"),
      inContext { el =>
        List(
          onPointerDown --> { e =>
            if live.isEmpty then start() match
              case scala.None => onRefused()
              case Some(d) =>
                scala.util.Try(el.ref.setPointerCapture(e.pointerId))
                live = Some(Live(e.pointerId, d, Glide(feel(), el.ref.clientWidth, d.limits), e.clientX, e.clientY,
                  e.clientX, e.clientY, e.timeStamp, (0.0, 0.0)))
                active.set(true)
          },
          onPointerMove --> { e =>
            live.filter(_.id == e.pointerId).foreach { l =>
              l.glide.slide(e.clientX - l.x, e.clientY - l.y, e.timeStamp - l.t)
              l.x = e.clientX; l.y = e.clientY; l.t = e.timeStamp
              if l.glide.snapped != l.last then { l.last = l.glide.snapped; buzz(feel(), 6) }
              val (x, y) = l.glide.shown
              l.drag.moved(x, y)
            }
          },
          onPointerUp --> (e => finish(e, el.ref)),
          onPointerCancel --> (e => finish(e, el.ref)),
        )
      },
      mods,
    )
