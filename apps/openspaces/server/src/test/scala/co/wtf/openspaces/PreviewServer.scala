package co.wtf.openspaces

import zio.*
import zio.http.*
import co.wtf.openspaces.auth.{AdminConfig, AdminGuard, AuthRoutes, AuthenticatedTicketService, CentralGrants}
import co.wtf.openspaces.discussions.DiscussionState

/** OpenSpaces with sample discussions and no database, Slack or GitHub, for looking at the UI:
  *
  *   sbt "openspacesServer/Test/runMain co.wtf.openspaces.PreviewServer"
  *
  * then sign in by opening http://127.0.0.1:18090/api/test/auth?username=preview, and open
  * http://127.0.0.1:18090/. "preview" is an admin; a name starting with "pending" isn't approved.
  */
object PreviewServer extends ZIOAppDefault:
  val Port = 18090
  val Admin = "preview"

  private val signIn = Routes(
    Method.GET / "api" / "test" / "auth" -> handler { (req: Request) =>
      val username = req.url.queryParams.queryParam("username").getOrElse(Admin)
      def cookie(name: String, httpOnly: Boolean) = Header.SetCookie(
        Cookie.Response(name, username, isHttpOnly = httpOnly).copy(path = Some(Path.root), maxAge = Some(8.hours))
      )
      Response.redirect(URL.root).addHeader(cookie(TestGate.UserCookie, true)).addHeader(cookie("github_username", false))
    },
  )

  private val server =
    for
      socket   <- ZIO.service[BackendSocketApp]
      tickets  <- ZIO.service[TicketRoutesApp]
      auth     <- ZIO.service[AuthRoutes]
      admin    <- ZIO.service[AdminConfig]
      guarded   = AdminGuard(auth.routes).provideEnvironment(ZEnvironment(admin))
      routes    = TestGate(StaticFileRoutes.routes ++ signIn ++ socket.socketRoutes ++ tickets.routes ++ guarded)
      _        <- ZIO.logInfo(s"OpenSpaces preview: http://127.0.0.1:$Port/api/test/auth?username=$Admin")
      _        <- Server.serve(routes @@ Middleware.serveResources(Path.empty)).provide(Server.defaultWith(_.port(Port)))
    yield ()

  def run =
    server.provide(
      BackendSocketApp.layer,
      TicketRoutesApp.layer,
      AuthRoutes.layer,
      CentralGrants.layer(_ => ZIO.succeed(false)),
      SessionService.layer,
      AuthenticatedTicketService.layer,
      ZLayer.succeed(AdminConfig(Set(Admin), "test-channel")),
      InMemoryDiscussionDb.storeLayer(DiscussionState.exampleWithDiscussions),
      TestLayers.lightningTalkServiceLayer,
      TestLayers.hackathonProjectServiceLayer,
      TestLayers.activityServiceLayer,
      TestLayers.slackNotifierLayer,
      TestLayers.confirmedActionRepositoryLayer,
      TestLayers.userRepositoryLayer,
      TestLayers.locationServiceLayer,
      TestLayers.discussionRepositoryLayer,
      TestLayers.schedulingServiceLayer,
      RandomActionSpawner.layer(initialActive = false),
      ZLayer.succeed[co.wtf.openspaces.weather.WeatherService]((_, _) => ZIO.succeed(Nil)),
      co.wtf.openspaces.mcp.ScheduleEvents.layer,
    )
