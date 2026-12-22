package com.billding.platform.client

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import scala.scalajs.js
import scala.util.Try

/** Whether the device has a connection, as far as the browser knows. */
object Online:
  private lazy val now: Var[Boolean] =
    val v = Var(dom.window.navigator.onLine)
    dom.window.addEventListener("online", (_: dom.Event) => v.set(true))
    dom.window.addEventListener("offline", (_: dom.Event) => v.set(false))
    v
  def signal: Signal[Boolean] = now.signal

/** An id made on the device: a random UUID. */
object NewId:
  def apply(): String = js.Dynamic.global.crypto.randomUUID().asInstanceOf[String]

/** Work put off until things have been quiet for `ms`: saving a moment after the last change.
  *
  * {{{
  * val saving = Later(700)
  * saving(save(piece))   // each call starts the wait again, with the newest work
  * saving.flush()        // leaving the page: do it now if it's still waiting
  * }}}
  */
final class Later(ms: Int):
  private var timer = Option.empty[js.timers.SetTimeoutHandle]
  private var work  = () => ()

  def apply(what: => Unit): Unit =
    timer.foreach(js.timers.clearTimeout)
    work = () => what
    timer = Some(js.timers.setTimeout(ms.toDouble)(flush()))

  /** Whether something is still waiting to be done. */
  def waiting: Boolean = timer.isDefined

  /** Do what's waiting now; nothing if nothing is. */
  def flush(): Unit = timer.foreach { t =>
    js.timers.clearTimeout(t)
    timer = None
    work()
  }

/** The lock screen's and speaker's buttons, for something the page is playing. */
object MediaKeys:
  private def session = dom.window.navigator.asInstanceOf[js.Dynamic].mediaSession

  /** `action` is one of the Media Session API's: play, pause, previoustrack, nexttrack… */
  def on(action: String)(f: => Unit): Unit =
    if !js.isUndefined(session) then
      Try(session.setActionHandler(action, ((_: js.Any) => f): js.Function1[js.Any, Unit])): Unit

  /** What the lock screen says is playing. */
  def title(title: String, artist: String): Unit =
    if !js.isUndefined(session) && !js.isUndefined(js.Dynamic.global.MediaMetadata) then
      Try(session.metadata = js.Dynamic.newInstance(js.Dynamic.global.MediaMetadata)(js.Dynamic.literal(title = title, artist = artist))): Unit
