package com.billding.platform.client

import org.scalajs.dom

import scala.scalajs.js

/** Notices a WebSocket that died without saying so. A phone that's locked, or loses its signal, can
  * leave the browser calling a connection open for many minutes while nothing arrives. So the
  * server sends a beat every 10 seconds, and `dead` runs (once per connection) when:
  *
  *   - nothing has arrived for [[Heartbeat.Silence]], beat or not; or
  *   - the page is shown again after [[Heartbeat.Stale]] of quiet: not worth waiting to find out.
  *
  * `dead` should let go of the socket without waiting for its close event (which can take as long)
  * and connect again. Every app's sockets use this: [[LiveUpdates]] has it built in, and OpenSpaces,
  * whose connection is its own, tells it what happens:
  *
  * {{{
  * val heartbeat = Heartbeat(() => replaceSocket())
  * socket.onopen    = _ => heartbeat.opened()
  * socket.onmessage = e => if isBeat(e) then heartbeat.beat() else heartbeat.heard()
  * socket.onclose   = _ => heartbeat.closed()
  * heartbeat.stop() // leaving the page
  * }}}
  */
final class Heartbeat(dead: () => Unit):
  private var last = 0.0
  /** Whether silence means anything: while connecting, and once the server has sent a beat. */
  private var listening = false

  /** A connection was started: it's given as long to open as an open one is to speak. */
  def opening(): Unit = { last = js.Date.now(); listening = true }

  def opened(): Unit = { last = js.Date.now(); listening = false }

  /** Anything arrived. */
  def heard(): Unit = last = js.Date.now()

  /** The server's beat arrived. */
  def beat(): Unit = { last = js.Date.now(); listening = true }

  /** It closed, or was let go of: nothing to watch until the next one. */
  def closed(): Unit = listening = false

  private def check(limit: Double): Unit =
    if listening && dom.document.visibilityState == "visible" && js.Date.now() - last > limit then
      closed()
      dead()

  private val shown: js.Function1[dom.Event, Unit] = _ => check(Heartbeat.Stale)
  dom.document.addEventListener("visibilitychange", shown)
  private val timer = Every(5000)(check(Heartbeat.Silence))
  timer.start()

  def stop(): Unit =
    closed()
    timer.stop()
    dom.document.removeEventListener("visibilitychange", shown)

object Heartbeat:
  /** Two beats missed (ms). */
  val Silence = 25000.0

  /** One beat missed (ms). */
  val Stale = 12000.0
