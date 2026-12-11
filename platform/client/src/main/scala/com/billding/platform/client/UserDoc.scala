package com.billding.platform.client

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.Try

/** The signed-in person's document, the browser half of platform/db's `UserDocs`: kept on the
  * device as well, so it shows at once and with no signal, then refreshed from the server; each
  * change is saved to both, and a failed save stays on the device and says so in `notice`.
  *
  * {{{
  * val prefs = UserDoc("myapp.prefs", Prefs())
  * prefs.load()
  * div(prefs.notice.view, child <-- prefs.signal.map(p => ...), button(onClick --> (_ => prefs.update(_.copy(...)))))
  * }}}
  */
final class UserDoc[A: JsonCodec](key: String, empty: A, path: String = "/api/me"):
  private val state = Var(Option.empty[A])

  /** Failures to load or save, in words; put `notice.view` on the page. */
  val notice: Notice = Notice()

  /** `None` until there's a copy on the device or an answer from the server. */
  val signal: Signal[Option[A]] = state.signal

  /** The document as it stands, or `empty` before it's loaded. */
  def now(): A = state.now().getOrElse(empty)

  /** Shows the device's copy at once, then the server's. */
  def load(): Unit =
    cached.foreach(a => state.set(Some(a)))
    Http.get[A](path).foreach {
      case Right(a)  => state.set(Some(a)); keep(a)
      case Left(err) =>
        if state.now().isEmpty then state.set(Some(empty))
        notice.fail(s"Couldn't load what you saved: $err")
    }

  /** Changes the document here, on the device and on the server. */
  def update(f: A => A): Unit =
    val next = f(now())
    state.set(Some(next)); keep(next)
    Http.put[A](path, next.toJson).foreach {
      case Right(_)  => notice.clear()
      case Left(err) => notice.fail(s"Not saved: $err (it's kept on this device)")
    }

  private def cached: Option[A] =
    Try(Option(dom.window.localStorage.getItem(key)).flatMap(_.fromJson[A].toOption)).toOption.flatten

  private def keep(a: A): Unit = Try(dom.window.localStorage.setItem(key, a.toJson)): Unit
