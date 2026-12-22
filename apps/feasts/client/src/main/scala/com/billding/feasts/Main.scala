package com.billding.feasts

import com.jamesward.tailwind4s.tw
import com.billding.platform.text.{EmailAddress, Links, Phrase}
import com.billding.cookbook.Ingredients
import com.billding.platform.client.{Alert, AppBar, Cached, FullScreen, Http, Online, Page, Pop, Pwa, Router, Settings, Share, SwipeCard}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js.Thenable.Implicits.*

/** Family Feasts in the browser.
  */
object Main:

  // ---- Routes ----

  enum Route:
    case Home(tag: Option[String], query: String)
    case Tags
    case RecipePage(id: String)
    case NewRecipe(link: Option[String] = None, review: Boolean = false)
    case NothingShared
    case EditRecipe(id: String)
    case Cook(id: String)

  /** Which page is showing, ignoring what's typed in search, so typing doesn't rebuild it. */
  private def pageOf(r: Route): Route = r match
    case Route.Home(_, _) => Route.Home(None, "")
    case other            => other

  private def parseRoute(): Route =
    Router.segments() match
      case List("tags")           => Route.Tags
      case List("recipes", "new") =>
        Router.param("review") match
          case Some(url) => Route.NewRecipe(Some(url), review = true)
          case None => Route.NewRecipe(Router.param("link"))
      // Android's Share menu (see share_target in the manifest). Apps put the link in "url" or,
      // more often, inside "text", so any of the three will do.
      case List("share") =>
        List("url", "text", "title").flatMap(Router.param).flatMap(Links.first).headOption match
          case Some(l) =>
            val to = Route.NewRecipe(Some(l))
            dom.window.history.replaceState(null, "", urlOf(to))
            to
          case None => Route.NothingShared
      case List("recipes", id, "edit") => Route.EditRecipe(id)
      case List("recipes", id, "cook") => Route.Cook(id)
      case "recipes" :: id :: _        => Route.RecipePage(id)
      case _                           => Route.Home(Router.param("tag"), Router.param("q").getOrElse(""))

  private[feasts] def urlOf(route: Route): String = route match
    case Route.Tags           => "/tags"
    case Route.RecipePage(id) => s"/recipes/${Router.encode(id)}"
    case Route.NewRecipe(l, review) => Router.query("/recipes/new", (if review then "review" else "link") -> l)
    case Route.NothingShared  => "/share"
    case Route.EditRecipe(id) => s"/recipes/${Router.encode(id)}/edit"
    case Route.Cook(id)       => s"/recipes/${Router.encode(id)}/cook"
    case Route.Home(tag, q)   => Router.query("/", "tag" -> tag, "q" -> Some(q))

  private val route = Router[Route](() => parseRoute(), urlOf)

  private[feasts] def cooking: Boolean = route.now() match
    case Route.Cook(_) => true
    case _             => false

  /** Moves to a page. `replace` for typing in search, so Back isn't one letter at a time. */
  private[feasts] def go(next: Route, replace: Boolean = false): Unit = route.go(next, replace)

  /** An in-app link: a real href (so long-press and new tabs work) that navigates without a reload. */
  private[feasts] def link(to: Route, mods: Modifier[HtmlElement]*): HtmlElement = route.link(to, mods*)

  // ---- Recipes, kept on the phone ----

  // Every recipe stays readable with no signal.
  private val recipes  = Cached[List[Recipe]]("feasts.recipes", "/api/recipes", "Could not load recipes.")
  private val error    = recipes.problem

  /** Keeps the list, and the copy on the phone, in step with a change just saved. */
  private def setRecipes(list: List[Recipe]): Unit = recipes.set(list)

  private def saveRecipe(id: Option[String], draft: RecipeDraft, done: Option[String] => Unit): Unit =
    val saving = id.fold(Http.post[Recipe]("/api/recipes", draft.toJson))(i => Http.put[Recipe](s"/api/recipes/${Router.encode(i)}", draft.toJson))
    saving.foreach {
      case Right(saved) =>
        val rest = recipes.now().getOrElse(Nil).filterNot(_.id == saved.id)
        setRecipes((saved :: rest).sortBy(_.title.toLowerCase))
        go(Route.RecipePage(saved.id), replace = id.isDefined)
      case Left(problem) => done(Some(s"Could not save. $problem"))
    }

  private def deleteRecipe(id: String, failed: String => Unit): Unit =
    Http.remove(s"/api/recipes/${Router.encode(id)}").foreach {
      case Right(()) =>
        Cooking.stop(id)
        setRecipes(recipes.now().getOrElse(Nil).filterNot(_.id == id))
        go(Route.Home(None, ""), replace = true)
      case Left(problem) => failed(s"Could not delete that. $problem")
    }

  def main(args: Array[String]): Unit =
    recipes.start()
    Pwa.Offline.register()
    Page.render(app)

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
            case None    => div(p(cls := "muted", "That recipe is gone."), link(Route.Home(None, ""), cls := "text-button", "All recipes"))
            case Some(r) => page(r)
      }
    )

  private lazy val settings: Settings = Settings()(Pop.setting)

  private def shell: HtmlElement =
    div(
      AppBar.withWordmark(
        link(Route.Home(None, ""), cls := "wordmark", img(src := "/icon.svg", alt := "", widthAttr := 28, heightAttr := 28), " Family Feasts"),
        settings,
        FullScreen.button("text-button full-screen"),
      ).amend(CookMode.cookingBar(inCookMode = false)),
      mainTag(
        child.maybe <-- Online.signal.map(on =>
          Option.unless(on)(Alert("No signal. Your saved recipes still work; editing needs a connection."))
        ),
        Alert.of(error),
        child <-- route.signal.map(pageOf).distinct.map {
          case Route.Home(_, _)     => homePage
          case Route.Tags           => tagsPage
          case Route.RecipePage(id) => recipePage(id)
          case Route.NewRecipe(l, review) => newRecipePage(l, review)
          case Route.NothingShared  =>
            div(
              h1("Nothing to import"),
              p(cls := "muted", "That share did not include a link. To import a recipe from photos, start a new recipe and add them there."),
              link(Route.NewRecipe(), cls := "button primary", "New recipe"),
            )
          case Route.EditRecipe(id) =>
            withRecipe(id)(r =>
              RecipeForm(RecipeForm.draftOf(r), editing = true, Online.signal, saveRecipe(Some(id), _, _), () => go(Route.RecipePage(id)))
            )
          case Route.Cook(_)        => div()
        },
      ),
    )

  private def tagLinks(tags: List[String], current: Option[String] = None, wrapper: String = "span"): Modifier[HtmlElement] =
    if tags.isEmpty then emptyMod
    else
      val links = tags.map(t => link(Route.Home(Some(t), ""), cls := "chip", if current.contains(t) then aria.current := "page" else emptyMod, t))
      if wrapper == "p" then p(cls := "chips", links) else span(cls := "chips", cls := tw"relative z-1", links)

  // ---- Pages ----

  private val homeQuery = route.signal.map { case Route.Home(t, q) => Some((t, q)); case _ => None }.changes.collect { case Some(tq) => tq }

  private def homePage: HtmlElement =
    val (tag0, q0) = route.now() match
      case Route.Home(t, q) => (t, q)
      case _                => (None, "")
    val state = homeQuery.toSignal((tag0, q0))
    div(
      div(
        cls := tw"mb-3", role := "search",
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
                cls := "muted", cls := tw"flex flex-wrap items-center justify-between gap-3 mb-3", role := "status",
                span(
                  s"${Phrase.count(shown.size, "recipe")} tagged ",
                  button(typ := "button", cls := "chip", aria.current := "page", aria.label := s"Stop filtering by $t",
                    onClick --> (_ => go(Route.Home(None, query))), t, span(aria.hidden := true, cls := tw"ml-1", "✕")),
                ),
                link(Route.Tags, cls := "text-button", "All tags"),
              )
            ),
            if list.isEmpty then p(cls := "muted", "No recipes yet.") else emptyNode,
            if query.nonEmpty && shown.isEmpty then
              p(
                cls := "muted", cls := tw"flex flex-wrap items-baseline gap-x-4 gap-y-2",
                span(s"Nothing ${tag.fold("")(t => s"tagged “$t” ")}matches “$query”."),
                tag.fold(emptyNode)(_ => button(typ := "button", cls := "text-button", "Search all recipes", onClick --> (_ => go(Route.Home(None, query))))),
              )
            else emptyNode,
            ul(
              cls := tw"list-none m-0 p-0",
              shown.map { r =>
                lazy val row: HtmlElement = li(cls := tw"mb-2", SwipeCard(div(
                  cls := "card", cls := tw"relative flex flex-col mb-0!",
                  link(Route.RecipePage(r.id), cls := tw"text-inherit! no-underline! after:absolute after:inset-0 after:content-['']", span(cls := tw"font-semibold", r.title)),
                  span(
                    cls := "hint",
                    s"${Phrase.count(r.ingredients.size, "ingredient")}${r.servings.fold("")(s => s" · serves $s")}",
                  ),
                  tagLinks(r.tags, tag),
                ), right = Some(SwipeCard.Side("🛒", () => GroceriesPanel.addUsual(r, row.ref)(e => error.set(Some(e))))), overLinks = true,
                  teach = if shown.headOption.contains(r) then "recipe-groceries" else ""))
                row
              },
            ),
          )
      },
      GroceriesPanel.said.view,
      link(Route.NewRecipe(), cls := tw"fixed right-4 bottom-[calc(1rem+var(--safe-bottom))] z-5 grid size-14 place-items-center rounded-full bg-(--accent) text-3xl text-(--on-accent)! no-underline! shadow-lg", aria.label := "Add a recipe", "+"),
    )

  private def tagsPage: HtmlElement =
    div(
      div(cls := tw"flex items-baseline justify-between", h1("Tags"), link(Route.Home(None, ""), cls := "text-button", "All recipes")),
      child <-- recipes.signal.map {
        case None => p(cls := "muted", "Loading…")
        case Some(list) =>
          val counts = list.flatMap(_.tags.distinct).groupMapReduce(identity)(_ => 1)(_ + _).toList.sortBy(_._1.toLowerCase)
          if counts.isEmpty then p(cls := "muted", "No recipes have tags yet.")
          else
            ul(cls := "chips", cls := tw"list-none p-0", counts.map((t, n) =>
              li(link(Route.Home(Some(t), ""), cls := "chip", t, span(cls := tw"ml-2 opacity-60", aria.label := Phrase.count(n, "recipe"), n.toString)))
            ))
      },
    )

  /** A new recipe starts on the import screen; the form follows, filled in or empty. */
  private def newRecipePage(sharedLink: Option[String], review: Boolean): HtmlElement =
    // None: importing. Some: the form, with what an import found (warnings None when typed by hand).
    val form = Var(Option.empty[(RecipeDraft, Option[List[String]])])
    val home = () => go(Route.Home(None, ""))
    div(
      child <-- form.signal.map {
        case None =>
          div(
            h1("New recipe"),
            ImportScreen(
              sharedLink, review,
              (draft, warnings) => { form.set(Some((draft, Some(warnings)))); dom.window.scrollTo(0, 0); true },
              () => form.set(Some((RecipeDraft(""), None))),
            ),
          )
        case Some((draft, warnings)) =>
          RecipeForm(draft, editing = false, Online.signal, saveRecipe(None, _, _), home, warnings, Some(() => form.set(None)))
      }
    )

  /** A link to this exact recipe. Installed, the app has no address bar to copy it from. */
  private def shareButton(r: Recipe): HtmlElement =
    val said = Var("Share")
    button(
      typ := "button", cls := "button",
      child.text <-- said.signal,
      onClick --> { _ =>
        Share(r.title, dom.window.location.origin + urlOf(Route.RecipePage(r.id))).foreach { outcome =>
          val words = outcome match
            case Share.Outcome.Shared  => "Share"
            case Share.Outcome.Copied  => "Link copied"
            case Share.Outcome.Refused => "Couldn't copy"
          said.set(words)
          dom.window.setTimeout(() => said.set("Share"), 2500)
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
      Alert.of(problem),
    )

  private def recipePage(id: String): HtmlElement =
    div(
      child <-- recipes.signal.map {
        case None => p(cls := "muted", "Loading…")
        case Some(list) =>
          list.find(_.id == id) match
            case None => div(p(cls := "muted", "That recipe is gone."), link(Route.Home(None, ""), cls := "text-button", "All recipes"))
            case Some(r) =>
              div(
                h1(r.title),
                p(
                  cls := "muted",
                  r.servings.fold("Servings not set")(s => s"Serves $s"),
                  r.sourceUrl.fold(emptyNode)(u => span(" · ", a(href := u, target := "_blank", rel := "noreferrer", "source"))),
                ),
                tagLinks(r.tags, wrapper = "p"),
                h2("Ingredients"),
                ul(cls := "list", r.ingredients.map(i => li(cls := tw"border-0 border-b border-(--line) py-2", cls := (if i.onList then "" else "muted"), Ingredients.format(i)))),
                GroceriesPanel(r),
                if r.steps.nonEmpty then div(h2("Steps"), ol(cls := tw"m-0 pl-5 space-y-3", r.steps.map(s => li(s.text)))) else emptyNode,
                r.notes.filter(_.nonEmpty).fold(emptyNode)(n => div(h2("Notes"), p(cls := tw"whitespace-pre-wrap", n))),
                p(
                  cls := "hint", cls := tw"pt-6",
                  s"Added by ${EmailAddress.firstName(r.createdBy)}",
                  if r.updatedBy != r.createdBy then s", last edited by ${EmailAddress.firstName(r.updatedBy)}" else "",
                ),
                recipeActions(r),
              )
      },
    )
