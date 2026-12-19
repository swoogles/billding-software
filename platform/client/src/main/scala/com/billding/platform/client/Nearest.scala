package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}

/** Picking things in a crowded picture with a finger: a tap takes the nearest thing within a
  * fingertip, and when several sit under it, `Nearest.Chooser` asks which one (a dancer on a stage,
  * a stop on a map, a seat in a plan).
  */
object Nearest:
  /** What a tap at `x`, `y` could mean, nearest first: the nearest point within `reach`, and any
    * others no more than `tie` further away. Empty when nothing is within reach.
    */
  def pick[A](points: Iterable[(A, Double, Double)], x: Double, y: Double, reach: Double, tie: Double): List[A] =
    val near = points.toList.map((a, px, py) => (a, math.hypot(px - x, py - y))).filter(_._2 <= reach).sortBy(_._2)
    near.headOption.fold(Nil)((_, d0) => near.takeWhile(_._2 <= d0 + tie).map(_._1))

  /** A small row of buttons by the finger, one per candidate. It stays open while several are
    * chosen in turn (a tap on it never reaches the picture behind), until `close`. Put `view`
    * inside a positioned element; `open` places it at `left`, `top` within that element.
    */
  final class Chooser[A](label: A => String, look: A => Modifier[HtmlElement], chosen: A => Boolean, choose: A => Unit):
    private val state = Var(Option.empty[(List[A], Double, Double)])
    private val bump  = Var(0)

    def open(options: List[A], left: Double, top: Double): Unit = state.set(Some((options, left, top)))
    def close(): Unit                                           = state.set(scala.None)
    def isOpen: Boolean                                         = state.now().nonEmpty

    val view: HtmlElement = div(
      child.maybe <-- state.signal.combineWith(bump.signal).map((s, _) => s).map(_.map { (options, left, top) =>
        div(cls := "chooser", role := "group", aria.label := "Which one?",
          styleAttr := s"left:${left}px;top:${top}px",
          onClick.stopPropagation --> (_ => ()),
          options.map(a =>
            button(typ := "button", cls := "chooser-option", cls("on") := chosen(a), aria.label := label(a), look(a), label(a),
              onClick.stopPropagation --> { _ => choose(a); bump.update(_ + 1) }))
        )
      })
    )
