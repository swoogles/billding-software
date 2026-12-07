package co.wtf.openspaces

import co.wtf.openspaces.auth.{AdminConfig, AdminGuard, AuthenticatedTicketService, AuthRoutes}
import co.wtf.openspaces.db._
import co.wtf.openspaces.discussions.SchedulingService
import co.wtf.openspaces.github.GitHubProfileService
import co.wtf.openspaces.hackathon.HackathonProjectService
import co.wtf.openspaces.lightning_talks.LightningTalkService
import co.wtf.openspaces.activities.ActivityService
import co.wtf.openspaces.location.LocationService
import co.wtf.openspaces.slack._
import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import zio._
import zio.http._
import zio.http.endpoint.openapi._

/** OpenSpaces as an app the host can serve, or that Backend can run on its own. */
object OpenSpacesApp extends HostedApp {
  val name      = "openspaces"
  val subdomain = "openspaces"
  // For now OpenSpaces keeps its own GitHub sign-in and approval list. Moving it to central
  // sign-in comes later.
  val access    = Access.Public

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] = {
    // The app's public URL: MCP's OAuth issuer and resource, and where the schedule view loads from.
    // APP_BASE_URL still wins when set, so existing deploys and ngrok setups keep their URL.
    val publicUrl = sys.env.get("APP_BASE_URL").map(_.trim).filter(_.nonEmpty)
      .getOrElse(context.publicUrl).stripSuffix("/")

    for {
      env    <- services(publicUrl).build
      _      <- ConfigCheck.logProblems
      // The jobs below start with `.fork`, which makes each one a child of the fiber that starts
      // it. That fiber has to outlive them, so it starts them and then waits until the host's
      // scope closes.
      _      <- (startBackgroundJobs *> ZIO.never).provideEnvironment(env).forkScoped
      routes <- allRoutes(publicUrl).provideEnvironment(env)
    } yield routes.provideEnvironment(env) @@ Middleware.serveResources(Path.empty)
  }

  private def allRoutes(publicUrl: String) = {
    val openAPI       = OpenAPIGen.fromEndpoints(title = "server", version = "1.0", RandomActionApi.endpoints)
    val swaggerRoutes = SwaggerUI.routes("docs", openAPI)
    for {
      statefulRoutes     <- ZIO.serviceWith[ApplicationState](_.routes)
      socketRoutes       <- ZIO.serviceWith[BackendSocketApp](_.socketRoutes)
      randomActionRoutes <- ZIO.serviceWith[RandomActionSpawner](_.routes)
      authRoutes         <- ZIO.serviceWith[AuthRoutes](_.routes)
      mcpEvents          <- ZIO.service[co.wtf.openspaces.mcp.ScheduleEvents.Extension]
      mcpOAuth           <- ZIO.service[co.wtf.openspaces.mcp.oauth.McpOAuth]
      // Slack OAuth routes are optional - only available if SLACK_CLIENT_ID is configured
      slackOAuthRoutes   <- ZIO.serviceWith[Option[SlackOAuthRoutes]](_.map(_.routes).getOrElse(Routes.empty))
    } yield
      // Admin endpoints need a verified admin's GitHub token (AdminGuard), not a claimed username.
      statefulRoutes ++ socketRoutes ++ AdminGuard(randomActionRoutes ++ authRoutes) ++ slackOAuthRoutes ++ swaggerRoutes ++
        co.wtf.openspaces.mcp.OpenSpacesMcp.routes(publicUrl, mcpOAuth, Some(mcpEvents.value))
  }

  private val startBackgroundJobs =
    for {
      // The random action spawner (runs in background, controlled via admin API)
      _ <- ZIO.serviceWithZIO[RandomActionSpawner](_.startSpawningRandomActions)
      // The real auto-scheduler every 30 minutes, anchored to 2026-03-03 09:00 MST.
      _ <- ZIO.serviceWithZIO[SchedulingService](_.startAutomaticScheduling)
      // Slack reply count refresh (gracefully handles missing permissions). 5-minute interval to
      // stay well within Slack rate limits.
      _ <- ZIO.serviceWithZIO[SessionService](_.startSlackReplyCountRefresh(interval = 5.minutes))
      // Keep websocket connections active so proxies (Fly, Heroku) do not drop them for idleness.
      _ <- ZIO.serviceWithZIO[SessionService](_.startWebSocketKeepAlive(interval = 25.seconds))
      // Location sharing expiration check (every 10 minutes)
      _ <- ZIO.serviceWithZIO[SessionService](_.startLocationExpirationCheck(interval = 10.minutes))
    } yield ()

  private def services(publicUrl: String) =
    ZLayer.make[
      ApplicationState & BackendSocketApp & RandomActionSpawner & AuthRoutes &
        co.wtf.openspaces.mcp.ScheduleEvents.Extension & co.wtf.openspaces.mcp.oauth.McpOAuth &
        Option[SlackOAuthRoutes] & SchedulingService & SessionService & RequestEnv
    ](
      ApplicationState.layer,
      BackendSocketApp.layer,
      SessionService.layer,
      SchedulingService.layer,
      LightningTalkService.layer,
      ActivityService.layer,
      LocationService.layer,
      // Also serves as ChaosControl: RandomActionSpawner implements it.
      RandomActionSpawner.layer(initialActive = false),
      GlyphiconService.layer,
      Client.default,
      AuthenticatedTicketService.layer,
      TicketRoutesApp.layer,
      // Database layers
      DbConfig.layer,
      DataSourceLive.layer, // runs Flyway migrations before any repository uses it
      UserRepository.layer,
      RoomRepository.layer,
      TimeSlotRepository.layer,
      GitHubProfileService.layer,
      co.wtf.openspaces.github.GitHubTokenResolver.layer,
      co.wtf.openspaces.weather.WeatherService.layer,
      co.wtf.openspaces.mcp.ScheduleEvents.layer,
      co.wtf.openspaces.mcp.InMemoryWebhookStore.layer,
      co.wtf.openspaces.mcp.ScheduleEvents.extensionLayer(),
      co.wtf.openspaces.mcp.oauth.GitHubLogin.live,
      co.wtf.openspaces.mcp.oauth.McpOAuth.layer(publicUrl),
      EventRepository.layer,
      DiscussionRepository.layer,
      TopicVoteRepository.layer,
      LightningTalkRepository.layer,
      HackathonProjectRepository.layer,
      HackathonProjectMemberRepository.layer,
      ActivityRepository.layer,
      ActivityInterestRepository.layer,
      ActivityDismissalRepository.layer,
      ConfirmedActionRepository.layer,
      PersistentDiscussionStore.layer,
      // Hackathon projects (Wednesday)
      HackathonProjectService.layer,
      // Slack integration
      SlackConfigEnv.layer,
      SlackNotifier.layer,
      SlackRosterMessageRepository.layer,
      // Slack OAuth (optional - requires SLACK_CLIENT_ID and SLACK_CLIENT_SECRET)
      SlackOAuthConfig.layer,
      ZLayer.fromZIO(
        for
          configOpt <- ZIO.service[Option[SlackOAuthConfig]]
          serviceOpt <- configOpt match
            case Some(config) =>
              for
                userRepo <- ZIO.service[UserRepository]
                client <- ZIO.service[Client]
              yield Some(SlackOAuthServiceLive(config, userRepo, client): SlackOAuthService)
            case None =>
              ZIO.logInfo("Slack OAuth not configured (missing SLACK_CLIENT_ID or SLACK_CLIENT_SECRET)") *>
              ZIO.succeed(None)
        yield serviceOpt
      ),
      ZLayer.fromZIO(
        ZIO.serviceWith[Option[SlackOAuthService]](_.map(SlackOAuthRoutes.apply))
      ),
      // Authorization
      AdminConfig.layer,
      AuthRoutes.layer,
    )

  /** What the routes still need at request time. */
  private type RequestEnv =
    co.wtf.openspaces.github.GitHubTokenResolver & AdminConfig & UserRepository & AuthenticatedTicketService &
      ChaosControl & co.wtf.openspaces.discussions.DiscussionStore & co.wtf.openspaces.weather.WeatherService &
      ActivityService & LightningTalkService & HackathonProjectService
}
