package com.billding.platform.client

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.Try

/** The person's document, the browser half of platform/db's `UserDocs`: kept on the device as
  * well, so it shows at once and with no signal, then refreshed from the server; each change is
  * saved to both, and a failed save stays on the device and says so in `notice`.
  *
  * On a page visitors can read (HostedApp.openToVisitors) someone signed out keeps their document
  * on the device only (`signedIn` turns false); once they sign in, a device copy made while signed
  * out goes up to the server if it has nothing yet.
  *
  * {{{
  * val prefs = UserDoc("myapp.prefs", Prefs())
  * prefs.load()
  * div(prefs.notice.view, child <-- prefs.signal.map(p => ...), button(onClick --> (_ => prefs.update(_.copy(...)))))
  * }}}
  */
final class UserDoc[A: JsonCodec](key: String, empty: A, path: String = "/api/me"):
  private val state     = Var(Option.empty[A])
  private val signedIn_ = Var(true)

  /** Failures to load or save, in words; put `notice.view` on the page. */
  val notice: Notice = Notice()

  /** `None` until there's a copy on the device or an answer from the server. */
  val signal: Signal[Option[A]] = state.signal

  /** False once the server says nobody is signed in: changes then stay on this device. */
  val signedIn: Signal[Boolean] = signedIn_.signal

  /** The document as it stands, or `empty` before it's loaded. */
  def now(): A = state.now().getOrElse(empty)

  /** Shows the device's copy at once, then the server's. */
  def load(): Unit =
    val device = cached
    device.foreach(a => state.set(Some(a)))
    Http.getIfSignedIn[A](path).foreach {
      case Right(None) =>
        signedIn_.set(false)
        if state.now().isEmpty then state.set(Some(empty))
      case Right(Some(a)) =>
        signedIn_.set(true)
        // Picked while signed out, on this device, and the account has nothing yet: keep it.
        val madeSignedOut = Try(Option(dom.window.localStorage.getItem(SignedOutKey)).isDefined).getOrElse(false)
        Try(dom.window.localStorage.removeItem(SignedOutKey))
        device.filter(d => madeSignedOut && a == empty && d != empty) match
          case Some(d) => update(_ => d)
          case None    => state.set(Some(a)); keep(a)
      case Left(err) =>
        if state.now().isEmpty then state.set(Some(empty))
        notice.fail(s"Couldn't load what you saved: $err")
    }

  /** Changes the document here, on the device and (when signed in) on the server. */
  def update(f: A => A): Unit =
    val next = f(now())
    state.set(Some(next)); keep(next)
    if !signedIn_.now() then Try(dom.window.localStorage.setItem(SignedOutKey, "1"))
    else
      Http.putIfSignedIn[A](path, next.toJson).foreach {
        case Right(Some(_)) => notice.clear()
        case Right(None)    => signedIn_.set(false); Try(dom.window.localStorage.setItem(SignedOutKey, "1"))
        case Left(err)      => notice.fail(s"Not saved: $err (it's kept on this device)")
      }

  /** Set while this device holds changes made signed out, so they're carried into the account. */
  private def SignedOutKey = s"$key.signed-out"

  private def cached: Option[A] =
    Try(Option(dom.window.localStorage.getItem(key)).flatMap(_.fromJson[A].toOption)).toOption.flatten

  private def keep(a: A): Unit = Try(dom.window.localStorage.setItem(key, a.toJson)): Unit
