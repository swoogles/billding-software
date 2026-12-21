package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** Keeps the screen on while something is going on (List's open trip, a recipe being cooked),
  * through the Screen Wake Lock API: `navigator.wakeLock.request('screen')`.
  *
  * Support (checked Dec 2026): Chrome/Edge 84+, Android Chrome, Firefox 126+, Safari 16.4+ in tabs.
  * iOS Home Screen apps were long reported to get nothing back (WebKit bug 254545), and a lock
  * may be refused after the app has been in the background. So it's feature-detected and any
  * refusal is ignored: no wake lock is the old behaviour, never an error.
  *
  * The browser drops the lock whenever the page is hidden, so it's asked for again each time the
  * page is shown while still wanted.
  *
  * {{{
  * WakeLock.whileTrue(tripOpen.combineWith(keepAwake).map(_ && _))   // in an element: on mount
  * }}}
  */
object WakeLock:
  /** Whether this browser has the API at all. */
  def supported: Boolean =
    val nav = dom.window.navigator.asInstanceOf[js.Dynamic]
    !js.isUndefined(nav.wakeLock) && nav.wakeLock != null

  /** What to do now: hold a lock only while it's wanted and the page is on screen. */
  enum Step:
    case Acquire, Release, Nothing

  /** The pure rule [[whileTrue]] follows (tested on its own). */
  def step(wanted: Boolean, visible: Boolean, held: Boolean): Step =
    if wanted && visible && !held then Step.Acquire
    else if (!wanted || !visible) && held then Step.Release
    else Step.Nothing

  /** Holds a screen wake lock while `wanted` is true and the page is visible, for as long as the
    * element it's put in is mounted (leaving releases it).
    */
  def whileTrue(wanted: Signal[Boolean]): Modifier[HtmlElement] =
    var want     = false
    var sentinel = Option.empty[js.Dynamic]
    var asking   = false

    def visible = dom.document.visibilityState == "visible"

    def release(): Unit =
      sentinel.foreach(s => scala.util.Try(s.release()))
      sentinel = None

    def sync(): Unit =
      // A lock the browser let go (page hidden) counts as gone.
      if sentinel.exists(_.released.asInstanceOf[js.UndefOr[Boolean]].contains(true)) then sentinel = None
      step(want, visible, sentinel.isDefined || asking) match
        case Step.Acquire if supported =>
          asking = true
          scala.util.Try(dom.window.navigator.asInstanceOf[js.Dynamic].wakeLock.request("screen").asInstanceOf[js.Promise[js.Dynamic]])
            .toOption
            .fold { asking = false } { p =>
              p.toFuture.onComplete { result =>
                asking = false
                result.foreach(s => if want && visible then sentinel = Some(s) else scala.util.Try(s.release()))
              }(using scala.concurrent.ExecutionContext.Implicits.global)
            }
        case Step.Release => release()
        case _            => ()

    val onVisibility: js.Function1[dom.Event, Unit] = _ => sync()
    Seq(
      wanted --> { w => want = w; sync() },
      onMountUnmountCallback(
        _ => dom.document.addEventListener("visibilitychange", onVisibility),
        _ => { dom.document.removeEventListener("visibilitychange", onVisibility); want = false; release() },
      ),
    )
