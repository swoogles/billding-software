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

  /** Fetches the server's copy now (or, while an [[Outbox]] that keeps this holds writes, once
    * they've gone: the server's copy wouldn't have them yet).
    */
  def refresh(): Unit = ask(): Unit

  /** [[refresh]], for when it's known to have changed (a live update said so): asked again, a few
    * times, if no answer comes, so one lost request doesn't leave the old copy on screen.
    */
  def catchUp(): Unit = catchUp(3000)

  private def catchUp(wait: Int): Unit =
    val n = ask()
    if n > 0 && wait < 60000 then
      dom.window.setTimeout(() => if shown < n then catchUp(wait * 2), wait): Unit

  // Requests are numbered as they're sent, so an answer that arrives after a later one's is dropped.
  private var asked  = 0
  private var shown  = 0
  /** A refresh was put off because writes were waiting. */
  private var missed = false

  /** Asks the server; the request's number, or 0 when it has to wait for writes. */
  private def ask(): Int =
    if held() then { missed = true; 0 }
    else
      asked += 1
      val n = asked
      Http.get[A](path).foreach {
        case Right(a) if held()    => missed = true
        case Right(a) if n > shown => shown = n; arrive(a); problem.set(None)
        case Right(_)              => ()
        case Left(_)               => if state.now().isEmpty then problem.set(Some(loadFailed))
      }
      n

  /** For [[Outbox]], its queue empty again: the refresh that was put off, if any. The answer to a
    * write may be from just before someone else's change, whose update came while it was on its way.
    */
  private[client] def released(): Unit =
    if missed then { missed = false; catchUp() }

  /** Changes what's shown and kept, e.g. a write the [[Outbox]] hasn't sent yet. Nothing happens
    * before there's a copy.
    */
  def update(f: A => A): Unit = state.now().foreach(a => set(f(a)))

  private var held: () => Boolean = () => false

  /** For [[Outbox.keep]]: refreshes wait while `busy` says so. */
  private[client] def holdWhile(busy: () => Boolean): Unit = held = busy

  /** Replaces what's shown and kept, e.g. after the page saved a change to the server. */
  def set(a: A): Unit =
    state.set(Some(a))
    Storage.setJson(key, a)

  /** [[set]], for a copy that came from the server: `onArrival` compares it with what's shown. */
  def arrive(a: A): Unit =
    val before = state.now()
    set(a)
    before.foreach(arrival(_, a))

  private var arrival: (A, A) => Unit = (_, _) => ()

  /** `f(before, after)` for each copy from the server that takes the place of one already shown: to
    * say what others changed. Changes made here ([[update]]) are in `before` already.
    */
  def onArrival(f: (A, A) => Unit): Unit = arrival = f

  private def cached: Option[A] =
    Storage.getJson[A](key)
