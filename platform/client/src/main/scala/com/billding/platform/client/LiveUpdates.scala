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
  * A connection can also die without a word (a phone locked, or walking out of signal): the browser
  * goes on calling it open, and nothing arrives. The server sends a beat every 10 seconds, so one
  * that's been silent for [[LiveUpdates.Silence]] is replaced; so is any that's quiet when the page is
  * shown again, and every one when the network changes.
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
  /** When this connection was last heard from (or was started). */
  private var heard        = 0.0
  /** Whether it has had a beat, so silence means something. */
  private var beats        = false

  private def quietFor: Double = js.Date.now() - heard

  private val onOnline: js.Function1[dom.Event, Unit]  = _ => if socket.isDefined then replace()
  private val onVisible: js.Function1[dom.Event, Unit] = _ =>
    if dom.document.visibilityState == "visible" && socket.isDefined && quietFor > LiveUpdates.Stale then replace()
  dom.window.addEventListener("online", onOnline)
  dom.document.addEventListener("visibilitychange", onVisible)
  private val watchdog = js.timers.setInterval(5000) {
    val connecting = socket.exists(_.readyState == dom.WebSocket.CONNECTING)
    if socket.isDefined && (beats || connecting) && quietFor > LiveUpdates.Silence then replace()
  }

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
    js.timers.clearInterval(watchdog)
    dom.window.removeEventListener("online", onOnline)
    dom.document.removeEventListener("visibilitychange", onVisible)
    letGo()

  /** Lets go of the socket without waiting for it to say it closed: a dead one takes minutes. */
  private def letGo(): Unit =
    val old = socket
    socket = None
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
      heard = js.Date.now()
      beats = false
      // Only the current socket counts: one let go of may still speak, or close much later.
      ws.onopen = _ =>
        if socket.contains(ws) then
          reconnect.connected()
          connectedVar.set(true)
      ws.onmessage = e =>
        if socket.contains(ws) then
          heard = js.Date.now()
          e.data match
            case LiveUpdates.Beat => beats = true
            case text: String     => text.fromJson[A].foreach(onMessage)
            case _                => ()
      ws.onclose = _ =>
        if socket.contains(ws) then
          socket = None
          connectedVar.set(false)
          reconnect.dropped()

object LiveUpdates:
  /** What platform/hosting's `LiveUpdates` sends every 10 seconds. */
  private val Beat = "ping"

  /** Silent this long (two beats missed), a connection is dead (ms). */
  val Silence = 25000.0

  /** Silent this long when the page is shown again, it isn't worth waiting to find out (ms). */
  private val Stale = 12000.0

  /** Starts listening at `path` (on this page's host), calling `onMessage` with each message. */
  def connect[A: JsonDecoder](path: String)(onMessage: A => Unit): LiveUpdates[A] = LiveUpdates(path, onMessage)
