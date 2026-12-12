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
  * @param onChange   called with the page before and after every move (Back and Forward too),
  *                   to load what the new page needs
  * @param scrollTop  whether a new page (not a replaced one) starts at the top
  */
final class Router[R](parse: () => R, url: R => String, onChange: (R, R) => Unit = (_: R, _: R) => (), scrollTop: Boolean = true):
  private val current = Var(parse())

  dom.window.addEventListener("popstate", (_: dom.Event) => move(parse()))

  def signal: Signal[R] = current.signal
  def now(): R          = current.now()

  /** Moves to `to`. `replace` keeps it out of Back (typing in a search box, a redirect). */
  def go(to: R, replace: Boolean = false): Unit =
    if replace then dom.window.history.replaceState(null, "", url(to))
    else
      dom.window.history.pushState(null, "", url(to))
      if scrollTop then dom.window.scrollTo(0, 0)
    move(to)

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

  private def move(to: R): Unit =
    val before = current.now()
    current.set(to)
    onChange(before, to)

object Router:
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
