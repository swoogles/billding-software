package com.billding.feasts

import com.billding.platform.claude.{Claude, ClaudeError}
import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, AppContext, HostedApp, SignedInUser}
import zio.*
import zio.http.*
import zio.json.*

/** Family Feasts: the family's recipes, and the grocery list that goes with them, at
  * feasts.family.<domain>. Moved from its own Firebase app; the family group gets in.
  */
object FeastsApp extends HostedApp:
  val name      = "feasts"
  val subdomain = "feasts.family"
  override val title       = "Family Feasts"
  override val description = "Our recipes, and the grocery list that goes with them"
  val access    = Access.Members(Set("family"))

  val Schema = "feasts"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      settings <- ZIO.fromEither(DbSettings.fromEnv(sys.env)).mapError(p => IllegalStateException(s"Feasts settings: $p"))
                    .tapError(e => ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage", "feasts-config"))
      reader   <- ZIO.fromEither(Claude.fromEnv(sys.env).map(_.map(ClaudeReader(_)))).mapError(p => IllegalStateException(s"Feasts settings: $p"))
                    .tapError(e => ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage", "feasts-config"))
      _        <- reader.fold(ZIO.logWarning("Recipe import is off: ANTHROPIC_API_KEY is not set") @@ ZIOAspect.annotated("stage", "feasts-config"))(_ =>
                    ZIO.logInfo(s"Recipe import is on, reading with ${Claude.Haiku}")
                  )
      pool     <- Database.pool(settings.inSchema(Schema))
      _        <- Database.migrate(pool, Schema)
    yield Api(RecipeStore(pool), reader).routes

/** The pages (one client-side app) and the recipe API. */
final class Api(store: RecipeStore, reader: Option[ClaudeReader] = None):
  private def resource(path: String, contentType: MediaType, extra: Header*): Response =
    Option(getClass.getClassLoader.getResourceAsStream(s"feasts/$path")) match
      case Some(in) =>
        val bytes = try in.readAllBytes() finally in.close()
        Response(body = Body.fromArray(bytes), headers = Headers(Header.ContentType(contentType) +: extra))
      case None => Response.text("Not found").status(Status.NotFound)

  /** What the phone sends to import: a link, or photos of the pages. */
  private final case class ImportRequest(url: Option[String] = None, photos: Option[List[RecipePhoto]] = None)
  private given JsonDecoder[RecipePhoto]   = DeriveJsonDecoder.gen
  private given JsonDecoder[ImportRequest] = DeriveJsonDecoder.gen

  /** Claude's reading of a recipe, as text the phone parses; or what went wrong, in plain words. */
  private def importRecipe(request: Request): Task[Response] =
    reader match
      case None => ZIO.succeed(json(Status.ServiceUnavailable, "Recipe import is not set up on the server yet."))
      case Some(claude) =>
        request.body.asString.map(_.fromJson[ImportRequest]).flatMap {
          case Right(ImportRequest(Some(url), _)) =>
            RecipePage.load(url)
              .tapError(e =>
                ZIO.logWarning(s"Recipe link refused: ${e.message}") @@
                  ZIOAspect.annotated("stage" -> "feasts-import-page", "upstream" -> e.upstream, "link" -> url.take(300))
              )
              .mapError(e => ClaudeError(e.status, e.message))
              .flatMap(page => claude.readPage(page, who(request)))
              .fold(e => json(Status.fromInt(e.status), e.message), text => Response.json(Map("text" -> text).toJson))
          case Right(ImportRequest(None, Some(photos))) =>
            claude.readPhotos(photos, who(request))
              .fold(e => json(Status.fromInt(e.status), e.message), text => Response.json(Map("text" -> text).toJson))
          case _ => ZIO.succeed(json(Status.BadRequest, s"Send a link, or between 1 and ${ClaudeReader.MaxPhotos} photos."))
        }

  private val page = handler(resource("index.html", MediaType.text.html))

  private def json(status: Status, error: String) = Response.json(Map("error" -> error).toJson).status(status)

  /** The saved recipe, or why not: no title, or a body that isn't a recipe. */
  private def draftOf(request: Request): Task[Either[Response, RecipeDraft]] =
    request.body.asString.map(_.fromJson[RecipeDraft].map(_.tidy) match
      case Left(_)                       => Left(json(Status.BadRequest, "that isn't a recipe"))
      case Right(d) if d.title.isEmpty   => Left(json(Status.BadRequest, "a recipe needs a title"))
      case Right(d)                      => Right(d)
    )

  private def who(request: Request) = SignedInUser.email(request).getOrElse("")

  private def create(request: Request): Task[Response] =
    draftOf(request).flatMap {
      case Left(refused) => ZIO.succeed(refused)
      case Right(draft)  =>
        store.create(draft, who(request)).flatMap(store.find).map(_.fold(json(Status.InternalServerError, "not saved"))(r =>
          Response.json(r.toJson).status(Status.Created)
        )) <* (ZIO.logInfo("Recipe added") @@ ZIOAspect.annotated("stage", "feasts-create"))
    }

  private def update(id: String, request: Request): Task[Response] =
    draftOf(request).flatMap {
      case Left(refused) => ZIO.succeed(refused)
      case Right(draft)  =>
        store.update(id, draft, who(request)).flatMap {
          case false => ZIO.succeed(json(Status.NotFound, "no such recipe"))
          case true  => store.find(id).map(_.fold(json(Status.NotFound, "no such recipe"))(r => Response.json(r.toJson)))
        }
    }

  private def handle(stage: String)(effect: Task[Response]): UIO[Response] =
    effect.catchAllCause(cause =>
      (ZIO.logErrorCause("Feasts request failed", cause) @@ ZIOAspect.annotated("stage", stage))
        .as(Response.json("""{"error":"something went wrong"}""").status(Status.InternalServerError))
    )

  val routes: Routes[Any, Response] = Routes(
    // Client-side routes all load the same page.
    Method.GET / ""                                -> page,
    Method.GET / "tags"                            -> page,
    Method.GET / "recipes" / string("id")          -> handler((_: String, _: Request) => resource("index.html", MediaType.text.html)),
    Method.GET / "recipes" / string("id") / string("view") ->
      handler((_: String, _: String, _: Request) => resource("index.html", MediaType.text.html)),
    Method.GET / "share"                           -> page,
    Method.GET / "client.js"                       -> handler(resource("client.js", MediaType.application.javascript)),
    // The service worker checks for itself on every launch, so it must never come from a cache.
    Method.GET / "sw.js"                           -> handler(resource("sw.js", MediaType.application.javascript, Header.CacheControl.NoCache)),
    Method.GET / "manifest.webmanifest"            -> handler(resource("manifest.webmanifest", MediaType("application", "manifest+json"))),
    Method.GET / "icons" / string("file")          -> handler((file: String, _: Request) =>
      if file.matches("""[a-z0-9-]+\.png""") then resource(s"icons/$file", MediaType.image.png) else Response.status(Status.NotFound)
    ),
    Method.POST / "api" / "import"                 -> handler((r: Request) => handle("feasts-import")(importRecipe(r))),
    Method.GET / "app.css"                         -> handler(resource("app.css", MediaType.text.css)),
    Method.GET / "icon.svg"                        -> handler(resource("icon.svg", MediaType.image.`svg+xml`)),
    Method.GET / "api" / "me"                      -> handler((r: Request) =>
      Response.json(Map("email" -> SignedInUser.email(r).getOrElse("")).toJson)
    ),
    Method.GET / "api" / "recipes"                 -> handler((_: Request) => handle("feasts-list")(store.all.map(rs => Response.json(rs.toJson)))),
    Method.POST / "api" / "recipes"                -> handler((r: Request) => handle("feasts-create")(create(r))),
    Method.PUT / "api" / "recipes" / string("id")  -> handler((id: String, r: Request) => handle("feasts-update")(update(id, r))),
    Method.DELETE / "api" / "recipes" / string("id") -> handler((id: String, _: Request) =>
      handle("feasts-delete")(store.delete(id).as(Response.status(Status.NoContent)))
    ),
    Method.GET / "api" / "recipes" / string("id")  -> handler((id: String, _: Request) =>
      handle("feasts-get")(store.find(id).map(_.fold(Response.json("""{"error":"no such recipe"}""").status(Status.NotFound))(r => Response.json(r.toJson))))
    ),
  )
