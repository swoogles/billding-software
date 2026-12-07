package com.billding.feasts

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.util.Try

/** Family Feasts in the browser. The markup and class names follow the original React app, so its
  * stylesheet (app.css) applies unchanged.
  */
object Main:

  // ---- Routes ----

  enum Route:
    case Home(tag: Option[String], query: String)
    case Tags
    case RecipePage(id: String)

  private def parseRoute(): Route =
    val path   = dom.window.location.pathname
    val params = new dom.URLSearchParams(dom.window.location.search)
    path.split("/").toList.filter(_.nonEmpty) match
      case List("tags")          => Route.Tags
      case "recipes" :: id :: _  => Route.RecipePage(js.URIUtils.decodeURIComponent(id))
      case _                     => Route.Home(Option(params.get("tag")).filter(_.nonEmpty), Option(params.get("q")).getOrElse(""))

  private def urlOf(route: Route): String = route match
    case Route.Tags          => "/tags"
    case Route.RecipePage(id) => s"/recipes/${js.URIUtils.encodeURIComponent(id)}"
    case Route.Home(tag, q) =>
      val ps = List(tag.map(t => s"tag=${js.URIUtils.encodeURIComponent(t)}"), Option.when(q.nonEmpty)(s"q=${js.URIUtils.encodeURIComponent(q)}")).flatten
      if ps.isEmpty then "/" else ps.mkString("/?", "&", "")

  private val route = Var(parseRoute())

  /** Moves to a page. `replace` for typing in search, so Back isn't one letter at a time. */
  private def go(next: Route, replace: Boolean = false): Unit =
    if replace then dom.window.history.replaceState(null, "", urlOf(next))
    else
      dom.window.history.pushState(null, "", urlOf(next))
      dom.window.scrollTo(0, 0)
    route.set(next)

  /** An in-app link: a real href (so long-press and new tabs work) that navigates without a reload. */
  private def link(to: Route, mods: Modifier[HtmlElement]*): HtmlElement =
    a(
      href := urlOf(to),
      onClick.filter(e => !(e.metaKey || e.ctrlKey || e.shiftKey)).preventDefault --> (_ => go(to)),
      mods,
    )

  // ---- Recipes, kept on the phone ----

  private val CacheKey = "feasts.recipes"
  private val recipes  = Var(Option.empty[List[Recipe]])
  private val error    = Var(Option.empty[String])
  private val online   = Var(dom.window.navigator.onLine)

  private def loadCached(): Unit =
    Try(Option(dom.window.localStorage.getItem(CacheKey))).toOption.flatten
      .flatMap(_.fromJson[List[Recipe]].toOption)
      .foreach(list => recipes.set(Some(list)))

  private def refresh(): Unit =
    dom.fetch("/api/recipes").toFuture
      .flatMap(r => if r.ok then r.text().toFuture else scala.concurrent.Future.failed(Exception(s"error ${r.status}")))
      .onComplete(_.fold(
        _ => if recipes.now().isEmpty then error.set(Some("Could not load recipes.")),
        text =>
          text.fromJson[List[Recipe]].foreach { list =>
            recipes.set(Some(list))
            error.set(None)
            // Every recipe stays readable with no signal.
            Try(dom.window.localStorage.setItem(CacheKey, text))
          },
      ))

  def main(args: Array[String]): Unit =
    dom.window.addEventListener("popstate", (_: dom.Event) => route.set(parseRoute()))
    dom.window.addEventListener("online", (_: dom.Event) => { online.set(true); refresh() })
    dom.window.addEventListener("offline", (_: dom.Event) => online.set(false))
    loadCached()
    refresh()
    val root = dom.document.getElementById("root")
    root.innerHTML = ""
    render(root, app)

  // ---- Shell ----

  private def app: HtmlElement =
    div(
      headerTag(
        cls := "bar",
        link(Route.Home(None, ""), cls := "wordmark", img(src := "/icon.svg", alt := "", widthAttr := 28, heightAttr := 28), " Family Feasts"),
        span(cls := "bar-links", a(href := "/auth/logout", cls := "link", "Sign out")),
      ),
      mainTag(
        child.maybe <-- online.signal.map(on =>
          Option.unless(on)(p(cls := "offline-note", role := "status", "No signal. Your saved recipes still work; editing needs a connection."))
        ),
        child.maybe <-- error.signal.map(_.map(e => p(cls := "error", e))),
        child <-- route.signal.map {
          case Route.Home(tag, q)   => homePage(tag, q)
          case Route.Tags           => tagsPage
          case Route.RecipePage(id) => recipePage(id)
        },
      ),
    )

  private def tagLinks(tags: List[String], current: Option[String] = None, wrapper: String = "span"): Modifier[HtmlElement] =
    if tags.isEmpty then emptyMod
    else
      val links = tags.map(t => link(Route.Home(Some(t), ""), cls := "tag", if current.contains(t) then aria.current := "page" else emptyMod, t))
      if wrapper == "p" then p(cls := "tags", links) else span(cls := "tags", links)

  // ---- Pages ----

  private def homePage(tag: Option[String], query: String): HtmlElement =
    div(
      div(
        cls := "search", role := "search",
        input(
          typ := "search", placeholder := "Search recipes and ingredients", aria.label := "Search recipes",
          defaultValue := query, autoCapitalize := "none", autoComplete := "off", spellCheck := false,
          onInput.mapToValue --> (q => go(Route.Home(tag, q), replace = true)),
        ),
      ),
      child <-- recipes.signal.map {
        case None => p(cls := "muted", "Loading…")
        case Some(list) =>
          val tagged = tag.fold(list)(t => list.filter(_.tags.contains(t)))
          val shown  = Search.recipes(tagged, query)
          div(
            tag.fold(emptyNode)(t =>
              div(
                cls := "filter-bar", role := "status",
                span(
                  s"${shown.size} ${if shown.size == 1 then "recipe" else "recipes"} tagged ",
                  button(typ := "button", cls := "tag tag-clear", aria.current := "page", aria.label := s"Stop filtering by $t",
                    onClick --> (_ => go(Route.Home(None, query))), t, " ", span(aria.hidden := true, "✕")),
                ),
                span(cls := "filter-links", link(Route.Tags, cls := "link", "All tags")),
              )
            ),
            if list.isEmpty then p(cls := "muted", "No recipes yet.") else emptyNode,
            if query.nonEmpty && shown.isEmpty then
              p(
                cls := "muted no-match",
                span(s"Nothing ${tag.fold("")(t => s"tagged “$t” ")}matches “$query”."),
                tag.fold(emptyNode)(_ => button(typ := "button", cls := "link", "Search all recipes", onClick --> (_ => go(Route.Home(None, query))))),
              )
            else emptyNode,
            ul(
              cls := "cards",
              shown.map { r =>
                li(
                  cls := "card",
                  link(Route.RecipePage(r.id), cls := "card-link", span(cls := "card-title", r.title)),
                  span(
                    cls := "card-meta",
                    s"${r.ingredients.size} ingredient${if r.ingredients.size == 1 then "" else "s"}${r.servings.fold("")(s => s" · serves $s")}",
                  ),
                  tagLinks(r.tags, tag),
                )
              },
            ),
          )
      },
    )

  private def tagsPage: HtmlElement =
    div(
      div(cls := "filter-bar", h1("Tags"), link(Route.Home(None, ""), cls := "link", "All recipes")),
      child <-- recipes.signal.map {
        case None => p(cls := "muted", "Loading…")
        case Some(list) =>
          val counts = list.flatMap(_.tags.distinct).groupMapReduce(identity)(_ => 1)(_ + _).toList.sortBy(_._1.toLowerCase)
          if counts.isEmpty then p(cls := "muted", "No recipes have tags yet.")
          else
            ul(cls := "tag-index", counts.map((t, n) =>
              li(link(Route.Home(Some(t), ""), cls := "tag", t, span(cls := "tag-count", aria.label := s"$n ${if n == 1 then "recipe" else "recipes"}", n.toString)))
            ))
      },
    )

  private def recipePage(id: String): HtmlElement =
    div(
      child <-- recipes.signal.map {
        case None => p(cls := "muted", "Loading…")
        case Some(list) =>
          list.find(_.id == id) match
            case None => div(p(cls := "muted", "That recipe is gone."), link(Route.Home(None, ""), cls := "link", "All recipes"))
            case Some(r) =>
              div(
                h1(r.title),
                p(
                  cls := "muted",
                  r.servings.fold("Servings not set")(s => s"Serves $s"),
                  r.sourceUrl.fold(emptyNode)(u => span(" · ", a(href := u, target := "_blank", rel := "noreferrer", cls := "inline-tap", "source"))),
                ),
                tagLinks(r.tags, wrapper = "p"),
                listonicButton(r.ingredients),
                h2("Ingredients"),
                ul(cls := "plain", r.ingredients.map(i => li(cls := (if i.onList then "" else "off-list"), Ingredients.format(i)))),
                if r.steps.nonEmpty then div(h2("Steps"), ol(cls := "steps", r.steps.map(s => li(s.text)))) else emptyNode,
                r.notes.filter(_.nonEmpty).fold(emptyNode)(n => div(h2("Notes"), p(cls := "notes", n))),
                p(
                  cls := "muted byline",
                  s"Added by ${r.createdBy.takeWhile(_ != '@')}",
                  if r.updatedBy != r.createdBy then s", last edited by ${r.updatedBy.takeWhile(_ != '@')}" else "",
                ),
              )
      },
    )

  // ---- Listonic ----

  /** Not a list name: Listonic shows it in its sheet, and there's no way to hide "create a new
    * list", so the field points at the real one instead.
    */
  private val ListNameHint = "Pick the shared Grocery list below"

  /** Listonic's script (loaded in index.html) turns a .listonic-button div into its own button.
    * It may arrive after the page, so each button waits for it, then is set up by hand.
    */
  private def listonicButton(ingredients: List[Ingredient]): HtmlElement =
    val items = Ingredients.toListonicItems(ingredients)
    if items.isEmpty then div()
    else
      val ready = Var(!js.isUndefined(dom.window.asInstanceOf[js.Dynamic].ListonicButton))
      div(
        cls := "listonic-wrap",
        div(
          cls := "listonic-button",
          dataAttr("items") := items,
          dataAttr("name") := ListNameHint,
          dataAttr("style") := """{"buttonText":"Add to grocery list"}""",
          onMountCallback { ctx =>
            val el = ctx.thisNode.ref
            def init(): Boolean =
              val lb = dom.window.asInstanceOf[js.Dynamic].ListonicButton
              if js.isUndefined(lb) then false
              else
                el.innerHTML = ""
                el.removeAttribute("data-initialized")
                lb.initButton(el)
                ready.set(true)
                true
            if !init() then
              var tries = 0
              lazy val timer: Int = dom.window.setInterval(() => {
                tries += 1
                if init() || tries > 66 then dom.window.clearInterval(timer)
              }, 150)
              timer
          },
        ),
        child.maybe <-- ready.signal.map(r => Option.unless(r)(p(cls := "muted small", "Loading the grocery button…"))),
      )
