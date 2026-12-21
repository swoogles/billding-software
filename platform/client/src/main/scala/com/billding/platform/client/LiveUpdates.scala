package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

/** Messages the server pushes over a WebSocket (platform/hosting's `LiveUpdates`). It stays connected on
  * its own ([[Reconnect]]): after a drop it tries again after 1, 2, 4… up to 30 seconds, and at once
  * when the network comes back or the page is shown again. The server's first message on every connection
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
  private var closed       = false
  private val reconnect    = Reconnect(() => open())

  /** Whether the page is hearing from the server right now. */
  val connected: Signal[Boolean] = connectedVar.signal

  open()

  /** Stops listening and stays closed. */
  def close(): Unit =
    closed = true
    reconnect.stop()
    socket.foreach(_.close())
    socket = None
    connectedVar.set(false)

  private def open(): Unit =
    if !closed && socket.isEmpty then
      val scheme = if dom.window.location.protocol == "https:" then "wss" else "ws"
      val ws     = new dom.WebSocket(s"$scheme://${dom.window.location.host}$path")
      socket = Some(ws)
      ws.onopen = _ =>
        reconnect.connected()
        connectedVar.set(true)
      ws.onmessage = e =>
        e.data match
          case text: String => text.fromJson[A].foreach(onMessage)
          case _            => ()
      ws.onclose = _ =>
        if socket.contains(ws) then socket = None
        connectedVar.set(false)
        if !closed then reconnect.dropped()

object LiveUpdates:
  /** Starts listening at `path` (on this page's host), calling `onMessage` with each message. */
  def connect[A: JsonDecoder](path: String)(onMessage: A => Unit): LiveUpdates[A] = LiveUpdates(path, onMessage)
