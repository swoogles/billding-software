package co.wtf.openspaces

import co.wtf.openspaces.auth.{AdminConfig, AdminGuard, AuthenticatedTicketService, AuthRoutes, CentralGrants, RequestIdentity}
import co.wtf.openspaces.db._
import co.wtf.openspaces.discussions.SchedulingService
import co.wtf.openspaces.auth.Profiles
import co.wtf.openspaces.hackathon.HackathonProjectService
import co.wtf.openspaces.lightning_talks.LightningTalkService
import co.wtf.openspaces.activities.ActivityService
import co.wtf.openspaces.location.LocationService
import co.wtf.openspaces.slack._
import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, AppView, HostedApp}
import zio._
import zio.http._
import zio.http.endpoint.openapi._

/** OpenSpaces as an app the host serves, at openspaces.<domain>, behind central sign-in. */
object OpenSpacesApp extends HostedApp {
  val name      = "openspaces"
  val subdomain = "openspaces"
  override val title       = "OpenSpaces"
  override val description = "Unconference topics, votes and the schedule"
  // Central sign-in, but no grant needed: OpenSpaces keeps its own approval list, so anyone can
  // sign in, ask for access, and wait for an admin.
  val access    = Access.SignedIn
  override val agentViews = List(AppView("schedule", "Live OpenSpaces schedule",
    base => new mcp.ScheduleApp(base, "openspaces_").html,
    nativeReads = Set("get_schedule", "show_schedule"), helpers = List("schedule_state", "live_ticket"),
    extraResources = List("https://github.com", "https://avatars.githubusercontent.com"), liveSocket = true))
  override val agentReads = List(
    AppRead.native("show_schedule", "Show the interactive event schedule with live updates."),
    AppRead.native("get_schedule", "Room and time grid for the conference."),
    AppRead.native("my_schedule", "My sessions and activities."),
    AppRead.native("list_topics", "Proposed topics and votes."),
    AppRead.native("list_activities", "Social activities and participants."),
    AppRead.native("list_lightning_talks", "Lightning talk proposals and assignments."),
    AppRead.native("list_hackathon_projects", "Projects and their members."),
  )
  // Attendees are developers: GitHub first (their avatar and name), Google as the fallback.
  override val preferredLogin = Some("github")
  // Its MCP server takes tokens from auth.<domain>, bound to OpenSpaces alone.
  override val servesMcp      = true
  // The schedule view (mcp/ScheduleApp) runs inside the AI assistant, with no cookie of ours:
  // its script and styles are public, and its live socket only answers a ticket from live_ticket.
  override val publicPaths    = Set("/agentview.js", "/app.css", "/discussions")
  // OpenSpaces still keeps its own approval list; a central grant approves on it, so the admin
  // page at auth.<domain>/admin can let people in. For them the grant is the one switch: OpenSpaces'
  // Revoke leaves them alone (see CentralGrants). Turning the grant off doesn't revoke by itself.
  override val grantGives     = "Approves them, as approving their access request in OpenSpaces does"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] = {
    // The app's public URL, from the host: where the MCP schedule view loads its script from.
    val publicUrl = context.publicUrl.stripSuffix("/")

    for {
      // The shared database, with OpenSpaces' tables in its own schema, migrated from db/openspaces.
      pool   <- context.database("openspaces")
      env    <- services(context, pool).build
      // The jobs below start with `.fork`, which makes each one a child of the fiber that starts
      // it. That fiber has to outlive them, so it starts them and then waits until the host's
      // scope closes.
      _      <- (startBackgroundJobs *> ZIO.never).provideEnvironment(env).forkScoped
      routes <- allRoutes(publicUrl).provideEnvironment(env)
    } yield RequestIdentity.middleware(
      routes.provideEnvironment(env),
      onGranted = approveGranted(env.get[UserRepository], env.get[CentralGrants].approved),
      isPending = pending(env.get[UserRepository], env.get[AdminConfig], env.get[CentralGrants].approved),
      onAdmin   = person => env.get[AdminConfig].noteCentralAdmin(Person.unwrap(person)),
      onName    = (person, name) => env.get[Profiles].noteName(Person.unwrap(person), name),
    )
  }

  /** Signed in but not approved yet (nor an admin). Approval is remembered in `seen`, so approved
    * people cost no query after the first.
    */
  private def pending(users: UserRepository, admins: AdminConfig, seen: Ref[Set[Person]])(person: Person): UIO[Boolean] = {
    import neotype.unwrap
    if (admins.isAdmin(person.unwrap)) ZIO.succeed(false)
    else
      seen.get.flatMap { known =>
        if (known.contains(person)) ZIO.succeed(false)
        else
          users.isApproved(person.unwrap)
            .tap(approved => ZIO.when(approved)(seen.update(_ + person)))
            .map(!_)
            .orElseSucceed(false)
      }
  }

  /** Someone holding a central grant for OpenSpaces is approved on its own list, once per person
    * per process (after that their grant is known to have been applied).
    */
  private def approveGranted(users: UserRepository, seen: Ref[Set[Person]])(person: Person): UIO[Unit] = {
    import neotype.unwrap
    ZIO.unlessZIODiscard(seen.get.map(_.contains(person))) {
      (for {
        result <- users.upsert(person.unwrap, Some(person.unwrap.takeWhile(_ != '@')))
        _      <- ZIO.unless(result.user.approved)(
                    users.approveUser(person.unwrap) *>
                      (ZIO.logInfo("Approved through a central grant") @@ ZIOAspect.annotated("stage", "openspaces-grant"))
                  )
        _      <- seen.update(_ + person)
      } yield ()).catchAllCause(cause =>
        ZIO.logWarningCause("Couldn't apply a central grant; they stay pending", cause) @@ ZIOAspect.annotated("stage", "openspaces-grant")
      )
    }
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
      // Slack OAuth routes are optional - only available if SLACK_CLIENT_ID is configured
      slackOAuthRoutes   <- ZIO.serviceWith[Option[SlackOAuthRoutes]](_.map(_.routes).getOrElse(Routes.empty))
    } yield
      // Admin endpoints need a verified admin's GitHub token (AdminGuard), not a claimed username.
      statefulRoutes ++ socketRoutes ++ AdminGuard(randomActionRoutes ++ authRoutes) ++ slackOAuthRoutes ++ swaggerRoutes ++
        com.billding.platform.pwa.StaticPage.routes ++
        co.wtf.openspaces.mcp.OpenSpacesMcp.routes(publicUrl, Some(mcpEvents.value))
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

  private def services(context: AppContext, pool: javax.sql.DataSource) =
    val publicUrl = context.publicUrl.stripSuffix("/")
    ZLayer.make[
      ApplicationState & BackendSocketApp & RandomActionSpawner & AuthRoutes & CentralGrants &
        co.wtf.openspaces.mcp.ScheduleEvents.Extension &
        Option[SlackOAuthRoutes] & SchedulingService & SessionService & RequestEnv
    ](
      ApplicationState.layer,
      CentralGrants.layer(context.hasGrant),
      BackendSocketApp.layer,
      SessionService.layer,
      SchedulingService.layer,
      LightningTalkService.layer,
      ActivityService.layer,
      LocationService.layer,
      // Also serves as ChaosControl: RandomActionSpawner implements it.
      RandomActionSpawner.layer(initialActive = false, context.env),
      GlyphiconService.layer,
      Client.default,
      AuthenticatedTicketService.layer,
      TicketRoutesApp.layer,
      // Database layers
      ZLayer.succeed(pool),
      UserRepository.layer,
      RoomRepository.layer,
      TimeSlotRepository.layer,
      Profiles.layer,
      co.wtf.openspaces.weather.WeatherService.layer,
      co.wtf.openspaces.mcp.ScheduleEvents.layer,
      co.wtf.openspaces.mcp.InMemoryWebhookStore.layer,
      co.wtf.openspaces.mcp.ScheduleEvents.extensionLayer(),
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
      SlackConfigEnv.layer(context.env, publicUrl),
      SlackNotifier.layer,
      SlackRosterMessageRepository.layer,
      // Slack OAuth (optional - requires SLACK_CLIENT_ID and SLACK_CLIENT_SECRET)
      SlackOAuthConfig.layer(context.env, publicUrl),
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
      AdminConfig.layer(context.env),
      AuthRoutes.layer,
    )

  /** What the routes still need at request time. */
  private type RequestEnv =
    AdminConfig & UserRepository & AuthenticatedTicketService &
      ChaosControl & co.wtf.openspaces.discussions.DiscussionStore & co.wtf.openspaces.weather.WeatherService &
      ActivityService & LightningTalkService & HackathonProjectService & Profiles
}
