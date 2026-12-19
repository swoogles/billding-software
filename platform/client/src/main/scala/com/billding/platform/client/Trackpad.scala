package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** A pad under a picture that moves whatever is picked, like a laptop's trackpad: a finger slides
  * anywhere on it and the thing follows by the same relative amount, so nothing small has to be
  * hit or dragged on a phone. It works in the caller's own units (stage squares, metres, grid
  * cells): a slide across the whole pad moves `Feel.unitsPerWidth` of them, a fast swipe goes
  * further, and every move lands on a multiple of `Feel.step`. A quick tap near an edge nudges one
  * step that way. Two fingers turn or pinch what's picked, one gesture at a time and never sliding
  * (`Twist`), when the caller passes `twist`. It knows nothing about what moves; `start` and
  * `twist` decide.
  *
  * {{{
  * Trackpad(() => feel, () => Option.when(picked.nonEmpty)(new Trackpad.Drag {
  *   val limits = Trackpad.Limits(-3, 3, -2, 2)
  *   def moved(x: Double, y: Double) = preview(x, y)   // offsets from where the finger landed
  *   def done(x: Double, y: Double)  = commit(x, y)    // snapped; (0, 0) when nothing moved
  * }), onRefused = () => toast("Pick something first"), twist = () => Option.when(picked.nonEmpty)(new Trackpad.Twisting {
  *   def changed(t: Trackpad.Twist) = preview(t)        // t(point, pivot) turns or scales a point
  *   def done(t: Trackpad.Twist)    = commit(t)
  * }))
  * }}}
  */
object Trackpad:
  /** How the pad feels. `edge`: how much of the pad, from each side, counts as that side for a nudge. */
  final case class Feel(unitsPerWidth: Double = 8, boost: Boolean = true, step: Double = 0.5,
      snapWhileSliding: Boolean = true, buzz: Boolean = true, edge: Double = 0.25,
      turnStep: Double = 0, turnAfter: Double = math.toRadians(8), pinchAfter: Double = 0.08)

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

  /** What two fingers are doing. Whichever of turning or pinching passes its threshold first is
    * the whole gesture until a finger lifts; until then it's `Undecided`, which changes nothing.
    */
  enum Twist:
    case Undecided
    /** Clockwise on screen, in radians. */
    case Turn(radians: Double)
    case Pinch(scale: Double)

    /** Where `p` goes, turned or scaled around `pivot` (y grows downward, as on the screen). */
    def apply(p: (Double, Double), pivot: (Double, Double)): (Double, Double) =
      val (dx, dy) = (p._1 - pivot._1, p._2 - pivot._2)
      this match
        case Undecided  => p
        case Turn(a)    => (pivot._1 + dx * math.cos(a) - dy * math.sin(a), pivot._2 + dx * math.sin(a) + dy * math.cos(a))
        case Pinch(k)   => (pivot._1 + dx * k, pivot._2 + dy * k)

    /** A few words for the pad while it happens. */
    def label: String = this match
      case Undecided => "Turn or pinch…"
      case Turn(a)   => s"↻ ${math.round(math.toDegrees(a))}°"
      case Pinch(k)  => f"⤢ $k%.2f×"

  /** The middle of some points: what a group turns around. */
  def centre(ps: Iterable[(Double, Double)]): (Double, Double) =
    if ps.isEmpty then (0, 0) else (ps.map(_._1).sum / ps.size, ps.map(_._2).sum / ps.size)

  /** One two-finger gesture, from the second finger landing to either lifting. */
  trait Twisting:
    def changed(t: Twist): Unit
    def done(t: Twist): Unit

  /** The arithmetic of two fingers, apart from the page: where they landed, then where they are. */
  final class TwoFingers(feel: Feel, a: (Double, Double), b: (Double, Double)):
    private val angle0 = math.atan2(b._2 - a._2, b._1 - a._1)
    private val dist0  = math.max(20.0, math.hypot(b._1 - a._1, b._2 - a._2))
    private var lock: Option[Boolean] = scala.None   // Some(true) turning, Some(false) pinching

    def update(a: (Double, Double), b: (Double, Double)): Twist =
      val raw   = math.atan2(b._2 - a._2, b._1 - a._1) - angle0
      val turn  = math.atan2(math.sin(raw), math.cos(raw))
      val scale = math.min(4.0, math.max(0.2, math.hypot(b._1 - a._1, b._2 - a._2) / dist0))
      if lock.isEmpty then
        lock = if math.abs(turn) > feel.turnAfter then Some(true) else if math.abs(scale - 1) > feel.pinchAfter then Some(false) else scala.None
      lock match
        case Some(true)  => Twist.Turn(if feel.turnStep > 0 then math.round(turn / feel.turnStep) * feel.turnStep else turn)
        case Some(false) => Twist.Pinch(scale)
        case scala.None  => Twist.Undecided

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

  /** The pad. `onRefused` runs when a finger lands and `start` gives nothing to move. A second
    * finger ends the slide so far and asks `twist` for a turn or pinch; lifting one of two goes
    * back to sliding with the other. Anything in `mods` goes inside it, such as a hint.
    */
  def apply(feel: () => Feel, start: () => Option[Drag], onRefused: () => Unit, twist: () => Option[Twisting],
      mods: Modifier[HtmlElement]*): HtmlElement =
    final case class Live(id: Double, drag: Drag, glide: Glide, fromX: Double, fromY: Double, var x: Double, var y: Double,
        var t: Double, var last: (Double, Double), canTap: Boolean)
    final case class Two(ids: (Double, Double), twisting: Twisting, fingers: TwoFingers, var now: Twist)
    val down   = scala.collection.mutable.LinkedHashMap.empty[Double, (Double, Double)]
    var live   = Option.empty[Live]
    var two    = Option.empty[Two]
    val active = Var(false)
    val label  = Var("")
    def slide(id: Double, x: Double, y: Double, t: Double, width: Double, canTap: Boolean): Unit =
      start().foreach { d => live = Some(Live(id, d, Glide(feel(), width, d.limits), x, y, x, y, t, (0.0, 0.0), canTap)) }
    def endSlide(e: Option[dom.PointerEvent], el: dom.Element): Unit = live.foreach { l =>
      live = scala.None
      val f = feel()
      val tapped = l.canTap && e.exists(e => math.hypot(e.clientX - l.fromX, e.clientY - l.fromY) < 10)
      val r = el.getBoundingClientRect()
      val (x, y) = e.filter(_ => tapped).flatMap(e => nudge(f, (e.clientX - r.left) / r.width, (e.clientY - r.top) / r.height, l.drag.limits))
        .map { n => buzz(f, 10); n }.getOrElse(if tapped then (0.0, 0.0) else l.glide.snapped)
      l.drag.done(x, y)
    }
    def lifted(e: dom.PointerEvent, el: dom.Element): Unit =
      if down.remove(e.pointerId).isDefined then
        two.filter(t => t.ids._1 == e.pointerId || t.ids._2 == e.pointerId) match
          case Some(t) =>
            two = scala.None; label.set("")
            t.twisting.done(t.now)
            down.headOption.foreach { case (id, (x, y)) => slide(id, x, y, e.timeStamp, el.clientWidth, canTap = false) }
          case scala.None => if live.exists(_.id == e.pointerId) then endSlide(Some(e), el)
        if down.isEmpty then active.set(false)
    div(cls := "trackpad", cls("live") <-- active.signal, role := "application",
      aria.label := "Trackpad: slide to move what's picked, tap an edge to nudge it, two fingers to turn or pinch",
      span(cls := "trackpad-edge left", "‹"), span(cls := "trackpad-edge right", "›"),
      span(cls := "trackpad-edge up", "˄"), span(cls := "trackpad-edge down", "˅"),
      child.maybe <-- label.signal.map(t => Option.when(t.nonEmpty)(span(cls := "trackpad-readout", t))),
      inContext { el =>
        List(
          onPointerDown --> { e =>
            if down.isEmpty then
              start() match
                case scala.None => onRefused()
                case Some(d) =>
                  scala.util.Try(el.ref.setPointerCapture(e.pointerId))
                  down(e.pointerId) = (e.clientX, e.clientY)
                  live = Some(Live(e.pointerId, d, Glide(feel(), el.ref.clientWidth, d.limits), e.clientX, e.clientY,
                    e.clientX, e.clientY, e.timeStamp, (0.0, 0.0), canTap = true))
                  active.set(true)
            else if down.size == 1 && two.isEmpty then
              scala.util.Try(el.ref.setPointerCapture(e.pointerId))
              down(e.pointerId) = (e.clientX, e.clientY)
              endSlide(scala.None, el.ref)
              val (firstId, first) = down.head
              twist() match
                case Some(t) =>
                  two = Some(Two((firstId, e.pointerId), t, TwoFingers(feel(), first, (e.clientX, e.clientY)), Twist.Undecided))
                  label.set(Twist.Undecided.label)
                case scala.None => slide(firstId, first._1, first._2, e.timeStamp, el.ref.clientWidth, canTap = false)
          },
          onPointerMove --> { e =>
            if down.contains(e.pointerId) then down(e.pointerId) = (e.clientX, e.clientY)
            two match
              case Some(t) if t.ids._1 == e.pointerId || t.ids._2 == e.pointerId =>
                val now = t.fingers.update(down(t.ids._1), down(t.ids._2))
                if now != t.now then
                  if t.now == Twist.Undecided then buzz(feel(), 8)
                  t.now = now; label.set(now.label); t.twisting.changed(now)
              case _ =>
                live.filter(_.id == e.pointerId).foreach { l =>
                  l.glide.slide(e.clientX - l.x, e.clientY - l.y, e.timeStamp - l.t)
                  l.x = e.clientX; l.y = e.clientY; l.t = e.timeStamp
                  if l.glide.snapped != l.last then { l.last = l.glide.snapped; buzz(feel(), 6) }
                  val (x, y) = l.glide.shown
                  l.drag.moved(x, y)
                }
          },
          onPointerUp --> (e => lifted(e, el.ref)),
          onPointerCancel --> (e => lifted(e, el.ref)),
        )
      },
      mods,
    )
