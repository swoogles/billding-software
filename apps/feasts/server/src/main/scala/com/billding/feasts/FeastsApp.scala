package com.billding.feasts

import com.billding.cookbook.Ingredients
import com.billding.platform.llm.{LlmError, Need, Tier, llm}
import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp, Running, SignedInUser}
import com.billding.list.Groceries
import com.billding.platform.hosting.Refused
import com.billding.platform.hosting.Requests.{body, error, handle, me, refuse}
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
  private final case class ImportRequest(url: Option[String] = None, photos: Option[List[RecipePhoto]] = None)
  private given JsonDecoder[RecipePhoto]   = DeriveJsonDecoder.gen
  private given JsonDecoder[ImportRequest] = DeriveJsonDecoder.gen

  /** The LLM's reading of a recipe, as text the phone parses; or what went wrong, in plain words. */
  private def importRecipe(request: Request): Task[Response] =
    reader match
      case None => ZIO.succeed(error(Status.ServiceUnavailable, "Recipe import is not set up on the server yet."))
      case Some(reader) =>
        request.body.asString.map(_.fromJson[ImportRequest]).flatMap {
          case Right(ImportRequest(Some(url), _)) =>
            RecipePage.load(url)
              .tapError(e =>
                ZIO.logWarning(s"Recipe link refused: ${e.message}") @@
                  ZIOAspect.annotated("stage" -> "feasts-import-page", "upstream" -> e.upstream, "link" -> url.take(300))
              )
              .mapError(e => LlmError(e.status, e.message))
              .flatMap(page => reader.readPage(page, who(request)))
              .fold(e => error(Status.fromInt(e.status), e.message), text => Response.json(Map("text" -> text).toJson))
          case Right(ImportRequest(None, Some(photos))) =>
            reader.readPhotos(photos, who(request))
              .fold(e => error(Status.fromInt(e.status), e.message), text => Response.json(Map("text" -> text).toJson))
          case _ => ZIO.succeed(error(Status.BadRequest, s"Send a link, or between 1 and ${RecipeReader.MaxPhotos} photos."))
        }

  private val page = handler(web.page)

  /** The saved recipe, or why not: no title, or a body that isn't a recipe. */
  private def draftOf(request: Request): Task[Either[Response, RecipeDraft]] =
    request.body.asString.map(_.fromJson[RecipeDraft].map(_.tidy) match
      case Left(_)                       => Left(error(Status.BadRequest, "That isn't a recipe."))
      case Right(d) if d.title.isEmpty   => Left(error(Status.BadRequest, "A recipe needs a title."))
      case Right(d)                      => Right(d)
    )

  private def who(request: Request) = SignedInUser.email(request).getOrElse("")

  private def create(request: Request): Task[Response] =
    draftOf(request).flatMap {
      case Left(refused) => ZIO.succeed(refused)
      case Right(draft)  =>
        store.create(draft, who(request)).flatMap(store.find).map(_.fold(error(Status.InternalServerError, "It was not saved. Try again."))(r =>
          Response.json(r.toJson).status(Status.Created)
        )) <* (ZIO.logInfo("Recipe added") @@ ZIOAspect.annotated("stage", "feasts-create"))
    }

  private def update(id: String, request: Request): Task[Response] =
    draftOf(request).flatMap {
      case Left(refused) => ZIO.succeed(refused)
      case Right(draft)  =>
        store.update(id, draft, who(request)).flatMap {
          case false => ZIO.succeed(error(Status.NotFound, "No such recipe."))
          case true  => store.find(id).map(_.fold(error(Status.NotFound, "No such recipe."))(r => Response.json(r.toJson)))
        }
    }

  // ---- Groceries (the List app) ----

  private val RecipeId = "[a-zA-Z0-9_-]{1,100}"

  private def list: IO[Refused, Groceries] =
    groceries.someOrElseZIO(
      ZIO.logWarning("List isn't running, so Groceries can't be reached") @@ ZIOAspect.annotated("stage", "feasts-groceries-list") *>
        refuse(Status.ServiceUnavailable, "Groceries isn't reachable right now. Try again in a minute.")
    )

  private def recipe(id: String): IO[Throwable, Recipe] =
    refuse(Status.NotFound, "No such recipe.").unless(id.matches(RecipeId)) *>
      store.find(id).someOrElseZIO(refuse(Status.NotFound, "No such recipe."))

  private def status(g: Groceries, id: String, removal: Option[String] = None): Task[Response] =
    g.recipeStatus(id).map(n => Response.json(GroceryStatus(n, removal).toJson))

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
      Response.json(Map("email" -> SignedInUser.email(r).getOrElse("")).toJson)
    ),
    Method.GET / "api" / "recipes"                 -> handler((_: Request) => handle("feasts-list")(store.all.map(rs => Response.json(rs.toJson)))),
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
      handle("feasts-get")(store.find(id).map(_.fold(error(Status.NotFound, "No such recipe."))(r => Response.json(r.toJson))))
    ),
  ) ++ web.routes
