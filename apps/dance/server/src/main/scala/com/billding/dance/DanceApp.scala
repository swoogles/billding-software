package com.billding.dance

import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** Formations, at dance.<domain>: sketch a dance piece's formations by dragging X's and O's on the
  * stage, play them through, and download the piece for the dance-formations tools (which number
  * the dancers and build the Choreographic file). For the choreographer and whoever she grants.
  */
object DanceApp extends HostedApp:
  val name      = "dance"
  val subdomain = "dance"
  override val title       = "Formations"
  override val description = "Sketch a dance's formations with X's and O's"
  // Granted people only: grant someone app:dance at auth.<domain>/admin.
  val access    = Access.Members(Set.empty)

  val web = WebApp(
    folder          = "dance",
    name            = "Formations",
    shortName       = "Formations",
    description     = "Sketch a dance's formations with X's and O's.",
    themeColor      = "#1f6fd1",
    backgroundColor = "#f3f6fb",
  )

  val Schema = "dance"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      settings <- ZIO.fromEither(DbSettings.fromEnv(sys.env))
                    .mapError(problem => IllegalStateException(s"Dance settings: $problem"))
                    .tapError(e => ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage", "dance-config"))
      pool     <- Database.pool(settings.inSchema(Schema))
      _        <- Database.migrate(pool, Schema)
    yield Api(PieceStore(pool)).routes
