package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.scalajs.js

/** Messages the server pushes over a WebSocket (platform/hosting's `LiveUpdates`). It stays connected on
  * its own ([[Reconnect]]): after a drop it tries again after 1, 2, 4… up to 30 seconds, and at once
  * when the network comes back or the page is shown again. The server's first message on every connection
  * says to load everything, so a page that was away catches up.
  *
  * A connection can also die without a word (a phone locked, or walking out of signal): [[Heartbeat]]
  * notices, and it's replaced; so is every one when the network changes.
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
  private val heartbeat    = Heartbeat(() => replace())

  private val onOnline: js.Function1[dom.Event, Unit] = _ => if socket.isDefined then replace()
  dom.window.addEventListener("online", onOnline)

  /** Whether the page is hearing from the server right now. */
  val connected: Signal[Boolean] = connectedVar.signal

  /** Not connected for a few seconds now, so what's shown may be out of date: worth saying. */
  val away: Signal[Boolean] = connected.flatMapSwitch(on =>
    if on then Val(false) else EventStream.fromValue(true).delay(3000).startWith(false)).distinct

  open()

  /** Stops listening and stays closed. */
  def close(): Unit =
    closed = true
    reconnect.stop()
    heartbeat.stop()
    dom.window.removeEventListener("online", onOnline)
    letGo()

  /** Lets go of the socket without waiting for it to say it closed: a dead one takes minutes. */
  private def letGo(): Unit =
    val old = socket
    socket = None
    heartbeat.closed()
    old.foreach(_.close())
    connectedVar.set(false)

  private def replace(): Unit =
    letGo()
    open()

  private def open(): Unit =
    if !closed && socket.isEmpty then
      val scheme = if dom.window.location.protocol == "https:" then "wss" else "ws"
      val ws     = new dom.WebSocket(s"$scheme://${dom.window.location.host}$path")
      socket = Some(ws)
      heartbeat.opening()
      // Only the current socket counts: one let go of may still speak, or close much later.
      ws.onopen = _ =>
        if socket.contains(ws) then
          heartbeat.opened()
          reconnect.connected()
          connectedVar.set(true)
      ws.onmessage = e =>
        if socket.contains(ws) then
          heartbeat.heard()
          e.data match
            case LiveUpdates.Beat => heartbeat.beat()
            case text: String     => text.fromJson[A].foreach(onMessage)
            case _                => ()
      ws.onclose = _ =>
        if socket.contains(ws) then
          socket = None
          heartbeat.closed()
          connectedVar.set(false)
          reconnect.dropped()

object LiveUpdates:
  /** What platform/hosting's `LiveUpdates` sends every 10 seconds. */
  private val Beat = "ping"

  /** Starts listening at `path` (on this page's host), calling `onMessage` with each message. */
  def connect[A: JsonDecoder](path: String)(onMessage: A => Unit): LiveUpdates[A] = LiveUpdates(path, onMessage)
