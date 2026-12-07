package com.billding.feasts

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
      pool     <- Database.pool(settings.inSchema(Schema))
      _        <- Database.migrate(pool, Schema)
    yield Api(RecipeStore(pool)).routes

/** The pages (one client-side app) and the recipe API. */
final class Api(store: RecipeStore):
  private def resource(path: String, contentType: MediaType): Response =
    Option(getClass.getClassLoader.getResourceAsStream(s"feasts/$path")) match
      case Some(in) =>
        val bytes = try in.readAllBytes() finally in.close()
        Response(body = Body.fromArray(bytes), headers = Headers(Header.ContentType(contentType)))
      case None => Response.text("Not found").status(Status.NotFound)

  private val page = handler(resource("index.html", MediaType.text.html))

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
    Method.GET / "client.js"                       -> handler(resource("client.js", MediaType.application.javascript)),
    Method.GET / "app.css"                         -> handler(resource("app.css", MediaType.text.css)),
    Method.GET / "icon.svg"                        -> handler(resource("icon.svg", MediaType.image.`svg+xml`)),
    Method.GET / "api" / "me"                      -> handler((r: Request) =>
      Response.json(Map("email" -> SignedInUser.email(r).getOrElse("")).toJson)
    ),
    Method.GET / "api" / "recipes"                 -> handler((_: Request) => handle("feasts-list")(store.all.map(rs => Response.json(rs.toJson)))),
    Method.GET / "api" / "recipes" / string("id")  -> handler((id: String, _: Request) =>
      handle("feasts-get")(store.find(id).map(_.fold(Response.json("""{"error":"no such recipe"}""").status(Status.NotFound))(r => Response.json(r.toJson))))
    ),
  )
