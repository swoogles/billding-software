package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

/** Messages the server pushes over a WebSocket (platform/hosting's `LiveUpdates`). It stays connected on
  * its own: after a drop it tries again after 1, 2, 4… up to 30 seconds, and at once when the
  * network comes back or the page is shown again. The server's first message on every connection
  * says to load everything, so a page that was away catches up.
  *
  * {{{
  * val live = LiveUpdates.connect[Changed](s"/api/boards/$id/live") { c => if c.cards then loadCards() }
  * // leaving the page:
  * live.close()
  * }}}
  */
final class LiveUpdates[A: JsonDecoder] private (path: String, onMessage: A => Unit):
  private val connectedVar = Var(false)
  private var socket       = Option.empty[dom.WebSocket]
  private var retry        = Option.empty[Int]
  private var attempts     = 0
  private var closed       = false

  /** Whether the page is hearing from the server right now. */
  val connected: Signal[Boolean] = connectedVar.signal

  private val onOnline: scalajs.js.Function1[dom.Event, Unit]  = _ => open()
  private val onShown: scalajs.js.Function1[dom.Event, Unit]   = _ => if dom.document.visibilityState == "visible" then open()

  dom.window.addEventListener("online", onOnline)
  dom.document.addEventListener("visibilitychange", onShown)
  open()

  /** Stops listening and stays closed. */
  def close(): Unit =
    closed = true
    dom.window.removeEventListener("online", onOnline)
    dom.document.removeEventListener("visibilitychange", onShown)
    retry.foreach(dom.window.clearTimeout)
    socket.foreach(_.close())
    socket = None
    connectedVar.set(false)

  private def open(): Unit =
    retry.foreach(dom.window.clearTimeout)
    retry = None
    if !closed && socket.isEmpty then
      val scheme = if dom.window.location.protocol == "https:" then "wss" else "ws"
      val ws     = new dom.WebSocket(s"$scheme://${dom.window.location.host}$path")
      socket = Some(ws)
      ws.onopen = _ =>
        attempts = 0
        connectedVar.set(true)
      ws.onmessage = e =>
        e.data match
          case text: String => text.fromJson[A].foreach(onMessage)
          case _            => ()
      ws.onclose = _ =>
        if socket.contains(ws) then socket = None
        connectedVar.set(false)
        if !closed then
          val delay = math.min(30000, 1000 * (1 << math.min(attempts, 5)))
          attempts += 1
          retry = Some(dom.window.setTimeout(() => open(), delay))

object LiveUpdates:
  /** Starts listening at `path` (on this page's host), calling `onMessage` with each message. */
  def connect[A: JsonDecoder](path: String)(onMessage: A => Unit): LiveUpdates[A] = LiveUpdates(path, onMessage)
