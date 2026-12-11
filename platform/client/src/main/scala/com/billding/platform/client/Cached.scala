package com.billding.platform.client

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.Try

/** Something the page reads from its API and keeps on the device, so it shows at once and with no
  * signal: the saved copy first, then the server's, fetched again when the signal comes back.
  *
  * {{{
  * val recipes = Cached[List[Recipe]]("feasts.recipes", "/api/recipes", "Could not load recipes.")
  * recipes.start()
  * child <-- recipes.signal.map { case None => Text.muted("Loading…"); case Some(list) => ... }
  * }}}
  */
final class Cached[A: JsonCodec](key: String, path: String, loadFailed: String = "Could not load this."):
  private val state = Var(Option.empty[A])

  /** `None` until there's a saved copy or an answer from the server. */
  val signal: Signal[Option[A]] = state.signal

  /** Why there's nothing to show (no saved copy, and the server didn't answer); cleared on success. */
  val problem: Var[Option[String]] = Var(None)

  def now(): Option[A] = state.now()

  /** Shows the saved copy, fetches the server's, and fetches again whenever the signal returns. */
  def start(): Unit =
    cached.foreach(a => state.set(Some(a)))
    refresh()
    dom.window.addEventListener("online", (_: dom.Event) => refresh())

  /** Fetches the server's copy now. */
  def refresh(): Unit =
    Http.get[A](path).foreach {
      case Right(a) => set(a); problem.set(None)
      case Left(_)  => if state.now().isEmpty then problem.set(Some(loadFailed))
    }

  /** Replaces what's shown and kept, e.g. after the page saved a change to the server. */
  def set(a: A): Unit =
    state.set(Some(a))
    Try(dom.window.localStorage.setItem(key, a.toJson)): Unit

  private def cached: Option[A] =
    Try(Option(dom.window.localStorage.getItem(key)).flatMap(_.fromJson[A].toOption)).toOption.flatten
