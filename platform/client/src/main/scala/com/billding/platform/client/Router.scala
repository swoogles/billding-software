package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** An app's pages at real URLs, without reloads: Back and Forward work, a link can be opened in a
  * new tab or shared, and a reload lands on the same page. `R` is the app's own idea of a page
  * (usually an enum); `parse` reads it from the address bar and `url` writes it back.
  *
  * {{{
  * enum Route:
  *   case Home
  *   case Item(id: String)
  * val router = Router[Route](
  *   () => Router.segments() match
  *     case List("items", id) => Route.Item(id)
  *     case _                 => Route.Home,
  *   {
  *     case Route.Home     => "/"
  *     case Route.Item(id) => s"/items/${Router.encode(id)}"
  *   },
  * )
  * child <-- router.signal.map { case Route.Home => ...; case Route.Item(id) => ... }
  * router.link(Route.Item(id), "Open")
  * }}}
  *
  * The server answers every page path with the page (`WebApp.page`, or `web.files` for an app
  * that runs all in the browser).
  *
  * Each move to a new page (and Back and Forward) cross-fades the old page into the new one (a
  * View Transition) where the browser has them, unless the person asked for reduced motion, or
  * the browser already animated it (a swipe back on iOS). Elsewhere the page simply changes.
  *
  * @param onChange   called with the page before and after every move (Back and Forward too),
  *                   to load what the new page needs; it runs inside the transition, so what it
  *                   changes is part of the fade
  * @param scrollTop  whether a new page (not a replaced one) starts at the top
  */
final class Router[R](parse: () => R, url: R => String, onChange: (R, R) => Unit = (_: R, _: R) => (), scrollTop: Boolean = true):
  private val current = Var(parse())
  // Where the page is going: ahead of `current` while a transition waits to draw the new page.
  private var target = current.now()
  // Counts moves, so a fade still waiting to draw doesn't undo a later move drawn at once.
  private var moves = 0

  dom.window.addEventListener("popstate", (e: dom.Event) =>
    // The browser's own animation (iOS's swipe back) already showed the move: don't fade again.
    val animated = e.asInstanceOf[js.Dynamic].hasUAVisualTransition.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false)
    move(parse(), animate = !animated)
  )

  def signal: Signal[R] = current.signal
  def now(): R          = target

  /** Moves to `to`. `replace` keeps it out of Back (typing in a search box, a redirect). */
  def go(to: R, replace: Boolean = false): Unit =
    if replace then dom.window.history.replaceState(null, "", url(to))
    else dom.window.history.pushState(null, "", url(to))
    // A replaced page (typing in a search box, a redirect) changes in place, with no fade.
    move(to, animate = !replace, toTop = !replace && scrollTop)

  /** An in-app link: a real `href` (so long-press, new tabs and sharing work) that moves without a
    * reload when simply clicked.
    */
  def link(to: R, mods: Modifier[HtmlElement]*): HtmlElement =
    a(
      href := url(to),
      onClick.filter(e => !(e.metaKey || e.ctrlKey || e.shiftKey || e.altKey) && e.button == 0).preventDefault --> (_ => go(to)),
      mods,
    )

  def urlOf(to: R): String = url(to)

  private def move(to: R, animate: Boolean = true, toTop: Boolean = false): Unit =
    val before = target
    target = to
    moves += 1
    val mine = moves
    val draw = () =>
      if mine == moves then
        if toTop then dom.window.scrollTo(0, 0)
        current.set(to)
        onChange(before, to)
    if animate then Router.transition(draw()) else draw()

object Router:
  private var inTransition = false

  /** Runs `update` (changes to what's drawn) as a View Transition: the old screen cross-fades
    * into the new one. Without the browser's support, with reduced motion asked for, or inside
    * another transition's update, `update` simply runs now. With a transition it runs a moment
    * later (once the old screen is captured), so nothing after this call should rely on it.
    */
  def transition(update: => Unit): Unit =
    val document = dom.document.asInstanceOf[js.Dynamic]
    val run      = () => { inTransition = true; try update finally inTransition = false }
    val reduced  = dom.window.matchMedia("(prefers-reduced-motion: reduce)").matches
    if inTransition || reduced || js.isUndefined(document.startViewTransition) then run()
    else
      val started = scala.util.Try(document.startViewTransition(() => run()))
      started.toOption.filterNot(js.isUndefined).foreach { t =>
        // A transition skipped (the page hidden, another one started) still ran its update.
        List(t.ready, t.finished).foreach(_.asInstanceOf[js.Promise[Any]].`then`[Unit]((_: Any) => (), (_: Any) => ()))
      }
      if started.isFailure then run()
  /** The path's segments, decoded: `/recipes/a%20b/edit` is `List("recipes", "a b", "edit")`. */
  def segments(): List[String] =
    dom.window.location.pathname.split("/").toList.filter(_.nonEmpty).map(s => js.URIUtils.decodeURIComponent(s))

  /** A query parameter of the current address, if it's there and not empty. */
  def param(name: String): Option[String] =
    Option(new dom.URLSearchParams(dom.window.location.search).get(name)).filter(_.nonEmpty)

  /** `path` with the parameters that have a value: `query("/", "tag" -> Some("x"), "q" -> None)`
    * is `/?tag=x`.
    */
  def query(path: String, params: (String, Option[String])*): String =
    val ps = params.collect { case (k, Some(v)) if v.nonEmpty => s"${encode(k)}=${encode(v)}" }
    if ps.isEmpty then path else ps.mkString(s"$path?", "&", "")

  def encode(s: String): String = js.URIUtils.encodeURIComponent(s)
