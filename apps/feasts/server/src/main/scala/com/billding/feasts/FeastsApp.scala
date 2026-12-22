package com.billding.feasts

import com.billding.cookbook.Ingredients
import com.billding.platform.llm.{LlmError, Need, Tier, llm}
import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp, Running, SignedInUser}
import com.billding.list.Groceries
import com.billding.platform.hosting.Refused
import com.billding.platform.hosting.Requests.{body, checked, handle, me, ok, refuse}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*
import zio.json.*

/** Family Feasts: the family's recipes, at feasts.family.<domain>; a recipe's groceries go onto
  * the List app's Groceries. Moved from its own Firebase app; the family group gets in.
  */
object FeastsApp extends HostedApp:
  val name      = "feasts"
  val subdomain = "feasts.family"
  override val title       = "Family Feasts"
  override val description = "Our recipes, with their groceries one tap from the List app's Groceries"
  val access    = Access.Members(Set("family"))
  override val agentTools = FeastsTools.all
  override val agentReads = List(
    AppRead.get("list_recipes", "Family recipes with ingredients, grocery selections and steps.", "/api/recipes"),
    AppRead.byId("get_recipe", "One recipe by id from list_recipes.")(id => s"/api/recipes/$id"),
  )

  val Schema = "feasts"

  /** Installable, opens offline, and takes recipe links from the share sheet. */
  val web = WebApp(
    folder          = "feasts",
    name            = "Family Feasts",
    shortName       = "Feasts",
    description     = "Our recipes, and the grocery list that goes with them.",
    themeColor      = "#f6f4ee",
    backgroundColor = "#2f4a3a",
    acceptsShares   = true,
  )

  /** The recipes, for other apps in the host to read (TRMNL's recipe of the day). */
  val recipes = Running[RecipeStore]()

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      reader   <- context.llm("Recipe import", Tier.Cheap, Set(Need.Images, Need.Pdfs)).map(_.map(RecipeReader(_)))
      pool     <- context.database(Schema)
      store     = RecipeStore(pool)
      _        <- recipes.started(store)
    yield Api(store, reader, Groceries.running()).routes

/** The pages (one client-side app) and the recipe API. `groceries` is List's Groceries, called
  * in-process (both apps run in one host), or None when List isn't running.
  */
final class Api(store: RecipeStore, reader: Option[RecipeReader] = None, groceries: UIO[Option[Groceries]] = ZIO.none):
  import FeastsApp.web

  /** What the phone sends to import: a link, or photos of the pages. */
  private final case class ImportRequest(url: Option[String] = None, photos: Option[List[RecipePhoto]] = None) derives JsonDecoder

  private final case class Imported(text: String) derives JsonEncoder

  private def badImport = refuse(Status.BadRequest, s"Send a link, or between 1 and ${RecipeReader.MaxPhotos} photos.")

  /** The LLM's reading of a recipe, as text the phone parses; or what went wrong, in plain words. */
  private def importRecipe(request: Request): Task[Response] =
    for
      reader <- ZIO.fromOption(reader).orElse(refuse(Status.ServiceUnavailable, "Recipe import is not set up on the server yet."))
      in     <- body[ImportRequest](request).orElse(badImport)
      text   <- (in.url, in.photos) match
                  case (Some(url), _)       => fromPage(reader, url, who(request)).mapError(_.refused)
                  case (None, Some(photos)) => reader.readPhotos(photos, who(request)).mapError(_.refused)
                  case _                    => badImport
    yield ok(Imported(text))

  private def fromPage(reader: RecipeReader, url: String, by: String): IO[LlmError, String] =
    RecipePage.load(url)
      .tapError(e =>
        ZIO.logWarning(s"Recipe link refused: ${e.message}") @@
          ZIOAspect.annotated("stage" -> "feasts-import-page", "upstream" -> e.upstream, "link" -> url.take(300))
      )
      .mapError(e => LlmError(e.status, e.message))
      .flatMap(reader.readPage(_, by))

  private val page = handler(web.page)

  private def who(request: Request) = SignedInUser.email(request).getOrElse("")

  private def found(id: String): IO[Throwable, Recipe] =
    store.find(id).someOrElseZIO(refuse(Status.NotFound, "No such recipe."))

  private def create(request: Request): Task[Response] =
    for
      draft <- checked[RecipeDraft](request)(_.valid)
      id    <- store.create(draft, who(request))
      saved <- store.find(id).someOrElseZIO(refuse(Status.InternalServerError, "It was not saved. Try again."))
      _     <- ZIO.logInfo("Recipe added") @@ ZIOAspect.annotated("stage", "feasts-create")
    yield ok(saved).status(Status.Created)

  private def update(id: String, request: Request): Task[Response] =
    for
      draft <- checked[RecipeDraft](request)(_.valid)
      _     <- store.update(id, draft, who(request)).filterOrElse(identity)(refuse(Status.NotFound, "No such recipe."))
      saved <- found(id)
    yield ok(saved)

  // ---- Groceries (the List app) ----

  private val RecipeId = "[a-zA-Z0-9_-]{1,100}"

  private def list: IO[Refused, Groceries] =
    groceries.someOrElseZIO(
      ZIO.logWarning("List isn't running, so Groceries can't be reached") @@ ZIOAspect.annotated("stage", "feasts-groceries-list") *>
        refuse(Status.ServiceUnavailable, "Groceries isn't reachable right now. Try again in a minute.")
    )

  private def recipe(id: String): IO[Throwable, Recipe] =
    refuse(Status.NotFound, "No such recipe.").unless(id.matches(RecipeId)) *> found(id)

  private def status(g: Groceries, id: String, removal: Option[String] = None): Task[Response] =
    g.recipeStatus(id).map(n => ok(GroceryStatus(n, removal)))

  /** The chosen ingredients onto Groceries, as this recipe's (replacing what it had there). */
  private def addGroceries(id: String, request: Request): Task[Response] =
    for
      who    <- me(request)
      in     <- body[AddGroceries](request)
      r      <- recipe(id)
      chosen  = r.ingredients.filter(i => in.ingredients.contains(i.id) && Ingredients.forGroceries(i).nonEmpty)
      _      <- refuse(Status.BadRequest, "Pick at least one ingredient.").when(chosen.isEmpty)
      g      <- list
      _      <- g.addRecipe(r.id, r.title, chosen.map(i => Groceries.Item(i.name.replaceAll("[,<>]", " "), i.amount, i.unit)), who)
      _      <- ZIO.logInfo(s"Added ${chosen.size} ingredients to Groceries") @@ ZIOAspect.annotated("stage", "feasts-groceries-add")
      reply  <- status(g, r.id)
    yield reply

  val routes: Routes[Any, Response] = Routes(
    // Client-side routes all load the same page.
    Method.GET / ""                                -> page,
    Method.GET / "tags"                            -> page,
    Method.GET / "recipes" / string("id")          -> handler((_: String, _: Request) => web.page),
    Method.GET / "recipes" / string("id") / string("view") ->
      handler((_: String, _: String, _: Request) => web.page),
    Method.GET / "share"                           -> page,
    Method.POST / "api" / "import"                 -> handler((r: Request) => handle("feasts-import")(importRecipe(r))),
    Method.GET / "api" / "me"                      -> handler((r: Request) =>
      ok(Map("email" -> who(r)))
    ),
    Method.GET / "api" / "recipes"                 -> handler((_: Request) => handle("feasts-list")(store.all.map(ok(_)))),
    Method.POST / "api" / "recipes"                -> handler((r: Request) => handle("feasts-create")(create(r))),
    Method.PUT / "api" / "recipes" / string("id")  -> handler((id: String, r: Request) => handle("feasts-update")(update(id, r))),
    Method.DELETE / "api" / "recipes" / string("id") -> handler((id: String, _: Request) =>
      handle("feasts-delete")(store.delete(id).as(Response.status(Status.NoContent)))
    ),
    Method.GET / "api" / "recipes" / string("id") / "groceries" -> handler((id: String, _: Request) =>
      handle("feasts-groceries-status")(
        refuse(Status.NotFound, "No such recipe.").unless(id.matches(RecipeId)) *> list.flatMap(status(_, id))
      )
    ),
    Method.POST / "api" / "recipes" / string("id") / "groceries" -> handler((id: String, r: Request) =>
      handle("feasts-groceries-add")(addGroceries(id, r))
    ),
    // At once, with Undo: the answer carries the removal's id for the undo route below.
    Method.DELETE / "api" / "recipes" / string("id") / "groceries" -> handler((id: String, _: Request) =>
      handle("feasts-groceries-remove")(
        for
          _       <- refuse(Status.NotFound, "No such recipe.").unless(id.matches(RecipeId))
          g       <- list
          removal <- g.removeRecipe(id)
          reply   <- status(g, id, removal)
        yield reply
      )
    ),
    Method.POST / "api" / "groceries" / "undo" / string("removal") -> handler((removal: String, _: Request) =>
      handle("feasts-groceries-undo")(
        for
          _      <- refuse(Status.NotFound, "That can't be undone any more.").unless(removal.matches(RecipeId))
          g      <- list
          back   <- g.restore(removal).someOrElseZIO(refuse(Status.NotFound, "That can't be undone any more."))
          reply  <- status(g, back)
        yield reply
      )
    ),
    Method.GET / "api" / "recipes" / string("id")  -> handler((id: String, _: Request) =>
      handle("feasts-get")(found(id).map(ok(_)))
    ),
  ) ++ web.routes
