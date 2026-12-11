package com.billding.dance

import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** Move the Butte, at dance.<domain>: one tidy page for the show — the countdown, the dates for
  * the pieces you're in, rehearsals left, the leaders' teaching videos, links and to-dos. The
  * WhatsApp group stays where news lands first; this is the organized view.
  */
object DanceApp extends HostedApp:
  val name      = "dance"
  val subdomain = "dance"
  override val title       = "Move the Butte"
  override val description = "Countdown, schedule, videos and to-dos for the show"
  // Anyone signed in (an emailed link is enough): the leaders' videos and notes stay off the open web.
  val access    = Access.SignedIn

  val web = WebApp(
    folder          = "dance",
    name            = "Move the Butte",
    shortName       = "Butte",
    description     = "Countdown, schedule, videos and to-dos for Move the Butte.",
    themeColor      = "#7a3ff2",
    backgroundColor = "#f7f4ff",
  )

  val Schema = "dance"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      settings <- ZIO.fromEither(DbSettings.fromEnv(sys.env))
                    .mapError(problem => IllegalStateException(s"Dance settings: $problem"))
                    .tapError(e => ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage", "dance-config"))
      pool     <- Database.pool(settings.inSchema(Schema))
      _        <- Database.migrate(pool, Schema)
    yield Api(PeopleStore(pool)).routes
