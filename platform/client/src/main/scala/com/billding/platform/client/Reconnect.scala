package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** Getting a dropped connection back: `retry` runs after `firstMs`, then twice as long each time up
  * to `maxMs`, and at once when the network comes back or the page is shown again. A wait that
  * ends while the page is hidden or offline doesn't retry; the page coming back does.
  *
  * {{{
  * val reconnect = Reconnect(() => open())
  * socket.onopen = _ => reconnect.connected()
  * socket.onclose = _ => reconnect.dropped()
  * }}}
  */
final class Reconnect(retry: () => Unit, firstMs: Int = 1000, maxMs: Int = 30000):
  private val waitingVar = Var(false)
  private var round      = 0
  private var timer      = Option.empty[Int]
  private var stopped    = false

  /** Whether it's between a drop and the next connection. */
  val waiting: Signal[Boolean] = waitingVar.signal

  private def ready = dom.document.visibilityState == "visible" && dom.window.navigator.onLine

  private val comeBack: js.Function1[dom.Event, Unit] = _ => if waitingVar.now() && ready then tryNow()

  dom.window.addEventListener("online", comeBack)
  dom.document.addEventListener("visibilitychange", comeBack)

  /** The connection dropped (or a try failed): try again after the next wait. */
  def dropped(): Unit =
    if !stopped then
      clear()
      val delay = math.min(maxMs.toLong, firstMs.toLong << math.min(round, 16)).toInt
      round += 1
      waitingVar.set(true)
      timer = Some(dom.window.setTimeout(() => { timer = None; if ready then tryNow() }, delay))

  /** Connected: the next drop starts from the first wait again. */
  def connected(): Unit =
    clear()
    round = 0
    waitingVar.set(false)

  /** No more retries, and stops listening. */
  def stop(): Unit =
    stopped = true
    clear()
    dom.window.removeEventListener("online", comeBack)
    dom.document.removeEventListener("visibilitychange", comeBack)
    waitingVar.set(false)

  private def tryNow(): Unit =
    clear()
    if !stopped then retry()

  private def clear(): Unit =
    timer.foreach(dom.window.clearTimeout)
    timer = None
