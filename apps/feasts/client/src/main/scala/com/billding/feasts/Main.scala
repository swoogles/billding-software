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
    case NewRecipe(link: Option[String] = None)
    case NothingShared
    case EditRecipe(id: String)
    case Cook(id: String)

  /** Which page is showing, ignoring what's typed in search, so typing doesn't rebuild it. */
  private def pageOf(r: Route): Route = r match
    case Route.Home(_, _) => Route.Home(None, "")
    case other            => other

  private def parseRoute(): Route =
    val path   = dom.window.location.pathname
    val params = new dom.URLSearchParams(dom.window.location.search)
    path.split("/").toList.filter(_.nonEmpty) match
      case List("tags")          => Route.Tags
      case List("recipes", "new") => Route.NewRecipe(Option(params.get("link")).filter(_.nonEmpty))
      // Android's Share menu (see share_target in the manifest). Apps put the link in "url" or,
      // more often, inside "text", so any of the three will do.
      case List("share") =>
        List("url", "text", "title").flatMap(k => Option(params.get(k))).flatMap(RecipeImport.findLink).headOption match
          case Some(l) =>
            val to = Route.NewRecipe(Some(l))
            dom.window.history.replaceState(null, "", urlOf(to))
            to
          case None => Route.NothingShared
      case List("recipes", id, "edit") => Route.EditRecipe(js.URIUtils.decodeURIComponent(id))
      case List("recipes", id, "cook") => Route.Cook(js.URIUtils.decodeURIComponent(id))
      case "recipes" :: id :: _  => Route.RecipePage(js.URIUtils.decodeURIComponent(id))
      case _                     => Route.Home(Option(params.get("tag")).filter(_.nonEmpty), Option(params.get("q")).getOrElse(""))

  private[feasts] def urlOf(route: Route): String = route match
    case Route.Tags          => "/tags"
    case Route.RecipePage(id) => s"/recipes/${js.URIUtils.encodeURIComponent(id)}"
    case Route.NewRecipe(l)   => l.fold("/recipes/new")(u => s"/recipes/new?link=${js.URIUtils.encodeURIComponent(u)}")
    case Route.NothingShared  => "/share"
    case Route.EditRecipe(id) => s"/recipes/${js.URIUtils.encodeURIComponent(id)}/edit"
    case Route.Cook(id)       => s"/recipes/${js.URIUtils.encodeURIComponent(id)}/cook"
    case Route.Home(tag, q) =>
      val ps = List(tag.map(t => s"tag=${js.URIUtils.encodeURIComponent(t)}"), Option.when(q.nonEmpty)(s"q=${js.URIUtils.encodeURIComponent(q)}")).flatten
      if ps.isEmpty then "/" else ps.mkString("/?", "&", "")

  private val route = Var(parseRoute())

  /** Moves to a page. `replace` for typing in search, so Back isn't one letter at a time. */
  private[feasts] def cooking: Boolean = route.now() match
    case Route.Cook(_) => true
    case _             => false

  private[feasts] def go(next: Route, replace: Boolean = false): Unit =
    if replace then dom.window.history.replaceState(null, "", urlOf(next))
    else
      dom.window.history.pushState(null, "", urlOf(next))
      dom.window.scrollTo(0, 0)
    route.set(next)

  /** An in-app link: a real href (so long-press and new tabs work) that navigates without a reload. */
  private[feasts] def link(to: Route, mods: Modifier[HtmlElement]*): HtmlElement =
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

  /** Keeps the list, and the copy on the phone, in step with a change just saved. */
  private def setRecipes(list: List[Recipe]): Unit =
    recipes.set(Some(list))
    Try(dom.window.localStorage.setItem(CacheKey, list.toJson))

  private def errorFrom(r: dom.Response): scala.concurrent.Future[String] =
    r.text().toFuture.map(t => t.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).fold(s"error ${r.status}")(e => e.capitalize + "."))

  private def saveRecipe(id: Option[String], draft: RecipeDraft, done: Option[String] => Unit): Unit =
    val init = new dom.RequestInit {}
    init.method = if id.isDefined then dom.HttpMethod.PUT else dom.HttpMethod.POST
    init.headers = js.Dictionary("Content-Type" -> "application/json")
    init.body = draft.toJson
    dom.fetch(id.fold("/api/recipes")(i => s"/api/recipes/${js.URIUtils.encodeURIComponent(i)}"), init).toFuture
      .flatMap(r => if r.ok then r.text().toFuture.map(Right(_)) else errorFrom(r).map(Left(_)))
      .onComplete {
        case scala.util.Success(Right(text)) =>
          text.fromJson[Recipe] match
            case Right(saved) =>
              val rest = recipes.now().getOrElse(Nil).filterNot(_.id == saved.id)
              setRecipes((saved :: rest).sortBy(_.title.toLowerCase))
              go(Route.RecipePage(saved.id), replace = id.isDefined)
            case Left(_) => done(Some("Saved, but the reply was odd. Reload to see it."))
        case scala.util.Success(Left(problem)) => done(Some(s"Could not save: $problem"))
        case scala.util.Failure(_)             => done(Some("Could not save. Check your connection and try again."))
      }

  private def deleteRecipe(id: String, failed: String => Unit): Unit =
    val init = new dom.RequestInit {}
    init.method = dom.HttpMethod.DELETE
    dom.fetch(s"/api/recipes/${js.URIUtils.encodeURIComponent(id)}", init).toFuture.onComplete {
      case scala.util.Success(r) if r.ok =>
        Cooking.stop(id)
        setRecipes(recipes.now().getOrElse(Nil).filterNot(_.id == id))
        go(Route.Home(None, ""), replace = true)
      case _ => failed("Could not delete that. Deleting needs a connection.")
    }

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
    // Opens with no signal once installed. Not on localhost, where it would only get in the way.
    val sw = dom.window.navigator.asInstanceOf[js.Dynamic].serviceWorker
    if !js.isUndefined(sw) && !dom.window.location.hostname.endsWith("localhost") then sw.register("/sw.js")
    val root = dom.document.getElementById("root")
    root.innerHTML = ""
    render(root, app)

  // ---- Shell ----

  private def app: HtmlElement =
    div(
      child <-- route.signal.map { case Route.Cook(id) => Some(id); case _ => None }.distinct.map {
        case Some(id) => withRecipe(id)(r => CookMode(id, r))
        case None     => shell
      }
    )

  /** A page about one recipe, once the list is here. Built once, so a background refresh
    * doesn't wipe what's being typed.
    */
  private def withRecipe(id: String)(page: Recipe => HtmlElement): HtmlElement =
    div(
      child <-- recipes.signal.map(_.isDefined).distinct.map {
        case false => p(cls := "muted", "Loading…")
        case true =>
          recipes.now().getOrElse(Nil).find(_.id == id) match
            case None    => div(p(cls := "muted", "That recipe is gone."), link(Route.Home(None, ""), cls := "link", "All recipes"))
            case Some(r) => page(r)
      }
    )

  private def shell: HtmlElement =
    div(
      headerTag(
        cls := "bar",
        link(Route.Home(None, ""), cls := "wordmark", img(src := "/icon.svg", alt := "", widthAttr := 28, heightAttr := 28), " Family Feasts"),
        span(cls := "bar-links", FullScreen.button("link"), a(href := "/auth/logout", cls := "link", "Sign out")),
        CookMode.cookingBar(inCookMode = false),
      ),
      mainTag(
        child.maybe <-- online.signal.map(on =>
          Option.unless(on)(p(cls := "offline-note", role := "status", "No signal. Your saved recipes still work; editing needs a connection."))
        ),
        child.maybe <-- error.signal.map(_.map(e => p(cls := "error", e))),
        child <-- route.signal.map(pageOf).distinct.map {
          case Route.Home(_, _)     => homePage
          case Route.Tags           => tagsPage
          case Route.RecipePage(id) => recipePage(id)
          case Route.NewRecipe(l)   => newRecipePage(l)
          case Route.NothingShared  =>
            div(
              h1("Nothing to import"),
              p(cls := "muted", "That share did not include a link. To import a recipe from photos, start a new recipe and add them there."),
              link(Route.NewRecipe(), cls := "button primary", "New recipe"),
            )
          case Route.EditRecipe(id) =>
            withRecipe(id)(r =>
              RecipeForm(RecipeForm.draftOf(r), editing = true, online.signal, saveRecipe(Some(id), _, _), () => go(Route.RecipePage(id)))
            )
          case Route.Cook(_)        => div()
        },
      ),
    )

  private def tagLinks(tags: List[String], current: Option[String] = None, wrapper: String = "span"): Modifier[HtmlElement] =
    if tags.isEmpty then emptyMod
    else
      val links = tags.map(t => link(Route.Home(Some(t), ""), cls := "tag", if current.contains(t) then aria.current := "page" else emptyMod, t))
      if wrapper == "p" then p(cls := "tags", links) else span(cls := "tags", links)

  // ---- Pages ----

  private val homeQuery = route.signal.map { case Route.Home(t, q) => Some((t, q)); case _ => None }.changes.collect { case Some(tq) => tq }

  private def homePage: HtmlElement =
    val (tag0, q0) = route.now() match
      case Route.Home(t, q) => (t, q)
      case _                => (None, "")
    val state = homeQuery.toSignal((tag0, q0))
    div(
      div(
        cls := "search", role := "search",
        input(
          typ := "search", placeholder := "Search recipes and ingredients", aria.label := "Search recipes",
          autoCapitalize := "none", autoComplete := "off", spellCheck := false,
          value <-- state.map(_._2),
          onInput.mapToValue --> (q => go(Route.Home(route.now() match { case Route.Home(t, _) => t; case _ => None }, q), replace = true)),
        ),
      ),
      child <-- recipes.signal.combineWith(state).map {
        case (None, _, _) => p(cls := "muted", "Loading…")
        case (Some(list), tag, query) =>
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
      link(Route.NewRecipe(), cls := "fab", aria.label := "Add a recipe", "+"),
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

  /** A new recipe starts on the import screen; the form follows, filled in or empty. */
  private def newRecipePage(sharedLink: Option[String]): HtmlElement =
    // None: importing. Some: the form, with what an import found (warnings None when typed by hand).
    val form = Var(Option.empty[(RecipeDraft, Option[List[String]])])
    val home = () => go(Route.Home(None, ""))
    div(
      child <-- form.signal.map {
        case None =>
          div(
            h1("New recipe"),
            ImportScreen(
              sharedLink,
              (draft, warnings) => { form.set(Some((draft, Some(warnings)))); dom.window.scrollTo(0, 0); true },
              () => form.set(Some((RecipeDraft(""), None))),
            ),
          )
        case Some((draft, warnings)) =>
          RecipeForm(draft, editing = false, online.signal, saveRecipe(None, _, _), home, warnings, Some(() => form.set(None)))
      }
    )

  /** A link to this exact recipe: the phone's share sheet where there is one, else the clipboard.
    * Installed, the app has no address bar to copy it from.
    */
  private def shareButton(r: Recipe): HtmlElement =
    val copied = Var(Option.empty[Boolean])
    val url    = dom.window.location.origin + urlOf(Route.RecipePage(r.id))
    val nav    = dom.window.navigator.asInstanceOf[js.Dynamic]
    button(
      typ := "button", cls := "button",
      child.text <-- copied.signal.map {
        case Some(true)  => "Link copied"
        case Some(false) => "Couldn't copy"
        case None        => "Share"
      },
      onClick --> { _ =>
        if !js.isUndefined(nav.share) then
          // Cancelling the sheet is fine; nothing to report.
          nav.share(js.Dynamic.literal(title = r.title, url = url)).asInstanceOf[js.Promise[Unit]].toFuture.failed.foreach(_ => ())
        else
          dom.window.navigator.clipboard.writeText(url).toFuture.onComplete { done =>
            copied.set(Some(done.isSuccess))
            dom.window.setTimeout(() => copied.set(None), 2500)
          }
      },
    )

  private def recipeActions(r: Recipe): HtmlElement =
    val confirming = Var(false)
    val problem    = Var(Option.empty[String])
    div(
      div(
        cls := "actions",
        if r.steps.nonEmpty then link(Route.Cook(r.id), cls := "button primary", "Cook") else emptyNode,
        child <-- Cooking.now.signal.map(_.exists(_.id == r.id)).distinct.map(on =>
          button(typ := "button", cls := "button", aria.pressed := on.toString, if on then "✓ Cooking now" else "Add to cooking now",
            onClick --> (_ => if on then Cooking.stop(r.id) else Cooking.start(r.id, r.title)))
        ),
        link(Route.EditRecipe(r.id), cls := "button", "Edit"),
        shareButton(r),
        children <-- confirming.signal.map {
          case true => List(
              button(typ := "button", cls := "button danger", "Really delete", onClick --> (_ => deleteRecipe(r.id, e => problem.set(Some(e))))),
              button(typ := "button", cls := "button", "Keep", onClick --> (_ => confirming.set(false))),
            )
          case false => List(button(typ := "button", cls := "button", "Delete", onClick --> (_ => confirming.set(true))))
        },
      ),
      child.maybe <-- problem.signal.map(_.map(e => p(cls := "error", role := "alert", e))),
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
                recipeActions(r),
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
  private[feasts] def listonicButton(ingredients: List[Ingredient]): HtmlElement =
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
