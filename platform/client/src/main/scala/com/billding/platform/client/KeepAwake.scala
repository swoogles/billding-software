package com.billding.platform.client

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import scala.scalajs.js

/** Keeps the screen on, harder than [[WakeLock]] and for the whole page. The browser's wake lock
  * when it has one; otherwise (older iPads, and Home Screen apps before iPadOS 18.4) a tiny silent video playing on a loop, which
  * the device treats as something being watched. Either can be refused until someone taps, and
  * the lock is dropped whenever the app is hidden, so a tap or coming back to the app asks again.
  * If nothing works, `state` says so, for the page to tell people (Feasts' cook mode does).
  * A page that plays sound of its own uses WakeLock, which never starts a second player.
  */
object KeepAwake:
  enum State:
    case Off, Locked, Video
    case Failed(why: String)

  val state: Var[State] = Var(State.Off)

  private var lock: js.Dynamic | Null = null
  private var wanted                  = false
  private var asking                  = false

  // 16×16 black, 4 seconds, no sound: H.264 for Safari, WebM for browsers without it.
  private val BlankWebm = "data:video/webm;base64,GkXfo59ChoEBQveBAULygQRC84EIQoKEd2VibUKHgQJChYECGFOAZwEAAAAAAAKAEU2bdLpNu4tTq4QVSalmU6yBoU27i1OrhBZUrmtTrIHWTbuMU6uEElTDZ1OsggEcTbuMU6uEHFO7a1OsggJq7AEAAAAAAABZAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAVSalmsCrXsYMPQkBNgIxMYXZmNjEuMS4xMDBXQYxMYXZmNjEuMS4xMDBEiYhAr0AAAAAAABZUrmvBrgEAAAAAAAA414EBc8WIxBbVFwGybfGcgQAitZyDdW5kiIEAhoVWX1ZQOIOBASPjg4QdzWUA4ImwgRC6gRCagQISVMNn+nNzn2PAgGfImUWjh0VOQ09ERVJEh4xMYXZmNjEuMS4xMDBzc9VjwItjxYjEFtUXAbJt8WfIoEWjh0VOQ09ERVJEh5NMYXZjNjEuMy4xMDAgbGlidnB4Z8ihRaOIRFVSQVRJT05Eh5MwMDowMDowNC4wMDAwMDAwMDAAH0O2dUDJ54EAo6OBAACAEAIAnQEqEAAQAABHCIWFiIWEiAICAAwNYAD+/6tQgKOVgQH0ALEBAAEQEAAYABhYL/QACAAAo5WBA+gAsQEAARAQABgAGFgv9AAIAACjlYEF3ACxAQABEBAAGAAYWC/0AAgAAKOVgQfQALEBAAEQEAAYABhYL/QACAAAo5WBCcQAsQEAARAQABgAGFgv9AAIAACjlYELuACxAQABEBAAGAAYWC/0AAgAAKOVgQ2sALEBAAEQEBRgAGFgv9AAIAAAHFO7a5G7j7OBALeK94EB8YIBm/CBAw=="
  private val Blank     = "data:video/mp4;base64,AAAAIGZ0eXBpc29tAAACAGlzb21pc28yYXZjMW1wNDEAAANCbW9vdgAAAGxtdmhkAAAAAAAAAAAAAAAAAAAD6AAAD6AAAQAAAQAAAAAAAAAAAAAAAAEAAAAAAAAAAAAAAAAAAAABAAAAAAAAAAAAAAAAAABAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAgAAAm10cmFrAAAAXHRraGQAAAADAAAAAAAAAAAAAAABAAAAAAAAD6AAAAAAAAAAAAAAAAAAAAAAAAEAAAAAAAAAAAAAAAAAAAABAAAAAAAAAAAAAAAAAABAAAAAABAAAAAQAAAAAAAkZWR0cwAAABxlbHN0AAAAAAAAAAEAAA+gAAAAAAABAAAAAAHlbWRpYQAAACBtZGhkAAAAAAAAAAAAAAAAAABAAAABAABVxAAAAAAALWhkbHIAAAAAAAAAAHZpZGUAAAAAAAAAAAAAAABWaWRlb0hhbmRsZXIAAAABkG1pbmYAAAAUdm1oZAAAAAEAAAAAAAAAAAAAACRkaW5mAAAAHGRyZWYAAAAAAAAAAQAAAAx1cmwgAAAAAQAAAVBzdGJsAAAAuHN0c2QAAAAAAAAAAQAAAKhhdmMxAAAAAAAAAAEAAAAAAAAAAAAAAAAAAAAAABAAEABIAAAASAAAAAAAAAABFExhdmM2MS4zLjEwMCBsaWJ4MjY0AAAAAAAAAAAAAAAAGP//AAAALmF2Y0MBQsAe/+EAFmdCwB7ZHsBEAAADAAQAAAMAEDxYuSABAAVoy4PEyAAAABBwYXNwAAAAAQAAAAEAAAAUYnRydAAAAAAAAAWiAAAFogAAABhzdHRzAAAAAAAAAAEAAAAIAAAgAAAAABRzdHNzAAAAAAAAAAEAAAABAAAAHHN0c2MAAAAAAAAAAQAAAAEAAAAIAAAAAQAAADRzdHN6AAAAAAAAAAAAAAAIAAACiQAAAAsAAAALAAAACgAAAAoAAAAKAAAACgAAAAoAAAAUc3RjbwAAAAAAAAABAAADcgAAAGF1ZHRhAAAAWW1ldGEAAAAAAAAAIWhkbHIAAAAAAAAAAG1kaXJhcHBsAAAAAAAAAAAAAAAALGlsc3QAAAAkqXRvbwAAABxkYXRhAAAAAQAAAABMYXZmNjEuMS4xMDAAAAAIZnJlZQAAAtltZGF0AAACcgYF//9u3EXpvebZSLeWLNgg2SPu73gyNjQgLSBjb3JlIDE2NCByMzEwOCAzMWUxOWY5IC0gSC4yNjQvTVBFRy00IEFWQyBjb2RlYyAtIENvcHlsZWZ0IDIwMDMtMjAyMyAtIGh0dHA6Ly93d3cudmlkZW9sYW4ub3JnL3gyNjQuaHRtbCAtIG9wdGlvbnM6IGNhYmFjPTAgcmVmPTMgZGVibG9jaz0xOi0zOi0zIGFuYWx5c2U9MHgxOjB4MTExIG1lPWhleCBzdWJtZT03IHBzeT0xIHBzeV9yZD0yLjAwOjAuNzAgbWl4ZWRfcmVmPTEgbWVfcmFuZ2U9MTYgY2hyb21hX21lPTEgdHJlbGxpcz0xIDh4OGRjdD0wIGNxbT0wIGRlYWR6b25lPTIxLDExIGZhc3RfcHNraXA9MSBjaHJvbWFfcXBfb2Zmc2V0PS00IHRocmVhZHM9MSBsb29rYWhlYWRfdGhyZWFkcz0xIHNsaWNlZF90aHJlYWRzPTAgbnI9MCBkZWNpbWF0ZT0xIGludGVybGFjZWQ9MCBibHVyYXlfY29tcGF0PTAgY29uc3RyYWluZWRfaW50cmE9MCBiZnJhbWVzPTAgd2VpZ2h0cD0wIGtleWludD0yNTAga2V5aW50X21pbj0yIHNjZW5lY3V0PTQwIGludHJhX3JlZnJlc2g9MCByY19sb29rYWhlYWQ9NDAgcmM9Y3JmIG1idHJlZT0xIGNyZj0yMy4wIHFjb21wPTAuNjAgcXBtaW49MCBxcG1heD02OSBxcHN0ZXA9NCBpcF9yYXRpbz0xLjQwIGFxPTE6MS4yMACAAAAAD2WIhAXzn///D0UAAVefgAAAAAdBmjgL5zqAAAAAB0GaVAL5zqAAAAAGQZpgF851AAAABkGagBfOdQAAAAZBmqAXznUAAAAGQZrAF851AAAABkGa4BXOdQ=="

  private lazy val video: dom.HTMLVideoElement =
    val v = dom.document.createElement("video").asInstanceOf[dom.HTMLVideoElement]
    v.muted = true
    v.loop = true
    v.setAttribute("muted", "")
    v.setAttribute("playsinline", "")
    v.setAttribute("aria-hidden", "true")
    v.setAttribute("style", "position:fixed;width:1px;height:1px;opacity:0;pointer-events:none;bottom:0;left:0")
    for (src, kind) <- List(Blank -> "video/mp4", BlankWebm -> "video/webm") do
      val source = dom.document.createElement("source")
      source.setAttribute("src", src)
      source.setAttribute("type", kind)
      v.appendChild(source)
    dom.document.body.appendChild(v)
    v

  private def visible = dom.document.visibilityState == "visible"

  private def failed(stage: String, e: Any): Unit =
    val why = e match
      case err: js.Error => s"${err.name}: ${err.message}"
      case other         => String.valueOf(other)
    dom.console.warn(s"wake lock: $stage failed: $why")
    if wanted && lock == null then state.set(State.Failed(why))

  private def playVideo(): Unit =
    video.play().asInstanceOf[js.Promise[Unit]].`then`[Unit](
      (_: Unit) => if wanted && lock == null then state.set(State.Video) else video.pause(),
      (e: Any) => failed("video fallback", e),
    )

  private def request(): Unit =
    if wanted && lock == null && !asking && visible then
      val wl = dom.window.navigator.asInstanceOf[js.Dynamic].wakeLock
      if js.isUndefined(wl) then playVideo()
      else
        asking = true
        wl.request("screen").asInstanceOf[js.Promise[js.Dynamic]].`then`[Unit](
          (l: js.Dynamic) => {
            asking = false
            if !wanted then l.release()
            else
              lock = l
              state.set(State.Locked)
              video.pause()
              // Dropped by the browser (hidden, low battery): ask again if we still can.
              l.addEventListener("release", (_: dom.Event) => {
                if lock == l then lock = null
                if wanted then { state.set(State.Off); request() }
              })
            ()
          },
          (e: Any) => { asking = false; failed("wake lock", e); playVideo() },
        )

  dom.document.addEventListener("visibilitychange", (_: dom.Event) => if visible then request())

  def hold(): Unit =
    wanted = true
    request()

  /** A tap counts as permission where the first ask was refused. */
  def nudge(): Unit = if wanted && lock == null && state.now() != State.Video then request()

  def release(): Unit =
    wanted = false
    val l = lock
    lock = null
    state.set(State.Off)
    if l != null then l.nn.release()
    video.pause()
