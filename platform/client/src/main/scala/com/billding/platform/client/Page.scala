package com.billding.platform.client

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import scala.scalajs.js

/** Bringing something on the page into view. Jumps instead of gliding for someone who asked their
  * device for less motion.
  *
  * {{{
  * Scroll.to(el)                      // glides until it's in the middle of the screen
  * Scroll.toId("slot-9", block = "start")
  * Scroll.near(el)                    // the least movement that shows it; a no-op if it's showing
  * }}}
  */
object Scroll:
  /** `block` is where it ends up: start, center, end or nearest. */
  def to(el: dom.Element, block: String = "center", smooth: Boolean = true): Unit =
    val glide = smooth && !dom.window.matchMedia("(prefers-reduced-motion: reduce)").matches
    into(el, js.Dynamic.literal(block = block, behavior = if glide then "smooth" else "auto"))

  /** Does nothing if there's no such element. */
  def toId(id: String, block: String = "center"): Unit =
    Option(dom.document.getElementById(id)).foreach(to(_, block))

  def near(el: dom.Element): Unit = into(el, js.Dynamic.literal(block = "nearest", inline = "nearest"))

  private def into(el: dom.Element, how: js.Any): Unit = el.asInstanceOf[js.Dynamic].scrollIntoView(how): Unit

/** Something done every `ms` between `start()` and `stop()`; starting again starts the wait over.
  * To go on for as long as an element is on the page, use [[Every.mounted]].
  */
final class Every(ms: Int)(tick: => Unit):
  private var timer = Option.empty[js.timers.SetIntervalHandle]

  def start(): Unit =
    stop()
    timer = Some(js.timers.setInterval(ms.toDouble)(tick))

  def stop(): Unit =
    timer.foreach(js.timers.clearInterval)
    timer = None

object Every:
  /** `div(Every.mounted(30000)(now.set(js.Date.now())), …)` */
  def mounted(ms: Int)(tick: => Unit): Modifier[HtmlElement] =
    val every = Every(ms)(tick)
    onMountUnmountCallback(_ => every.start(), _ => every.stop())

/** `BackOnScreen(refresh())`: each time someone comes back to the page, for as long as it's open. */
object BackOnScreen:
  def apply(f: => Unit): Unit =
    dom.document.addEventListener("visibilitychange", (_: dom.Event) => if dom.document.visibilityState == "visible" then f)

/** Closes something open on a tap anywhere else. Goes on the thing that opens.
  *
  * The tap that opens it doesn't close it again, and a tap on its own button is left to the button.
  */
object TapOutside:
  def apply(open: Signal[Boolean])(close: => Unit): Modifier[HtmlElement] =
    inContext { el =>
      var isOpen, wasOpen = false
      Seq[Modifier[HtmlElement]](
        open --> { now => isOpen = now },
        // What was open before the tap did anything, then once everything under it has handled it.
        documentEvents(_.onClick.useCapture) --> { _ => wasOpen = isOpen },
        documentEvents(_.onClick) --> { e =>
          if wasOpen && isOpen && !el.ref.contains(e.target.asInstanceOf[dom.Node]) then close
        },
      )
    }

/** Holding a finger still on something. The tap that ends the hold isn't also a click. */
object LongPress:
  def apply(f: => Unit, ms: Int = 500): Modifier[HtmlElement] =
    var timer = 0; var held = false; var x = 0.0; var y = 0.0
    def cancel(): Unit = dom.window.clearTimeout(timer)
    Seq[Modifier[HtmlElement]](
      onPointerDown --> { e =>
        held = false; x = e.clientX; y = e.clientY; cancel()
        timer = dom.window.setTimeout(() => { held = true; f }, ms)
      },
      onPointerMove --> (e => if math.hypot(e.clientX - x, e.clientY - y) > 10 then cancel()),
      onPointerUp --> (_ => cancel()), onPointerCancel --> (_ => cancel()), onPointerLeave --> (_ => cancel()),
      onContextMenu.preventDefault --> (_ => ()),
      onClick.useCapture --> (e => if held then { held = false; e.stopPropagation(); e.preventDefault() }),
    )
