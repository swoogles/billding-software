package com.billding.dd

import com.billding.dd.audio.*
import com.billding.dd.db.*
import com.billding.dd.stick.*
import com.billding.dd.storage.*
import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** DistributedDiscussion (asynchronous podcasting) at discuss.<domain>.
  *
  * Anyone signed in may open it and join a discussion through an invite link; only people with a
  * grant for the app start discussions. Each discussion is visible to its participants alone.
  */
object DistributedDiscussionApp extends HostedApp:
  val name      = "distributeddiscussion"
  val subdomain = "discuss"
  override val title       = "DistributedDiscussion"
  override val description = "Record a podcast together, one turn at a time"
  override val grantGives  = "Lets them start discussions (anyone signed in can join one by invite)"
  val access    = Access.SignedIn

  /** Set once the app is up: whether an invite token is live, for email sign-in. */
  @volatile private var inviteOpen: String => UIO[Boolean] = _ => ZIO.succeed(false)

  /** Someone opening a live invite link (/join/<token>) may get an email sign-in link: that's how
    * invitees without Google or GitHub join.
    */
  override def welcomesByEmail(email: String, path: String): UIO[Boolean] =
    path match
      case s"/join/$token" => inviteOpen(token)
      case _               => ZIO.succeed(false)

  /** Installable, with each release offered as "Update app" like every other app. */
  val web = WebApp(
    folder          = "distributeddiscussion",
    name            = "Discuss",
    shortName       = "Discuss",
    description     = description,
    themeColor      = "#0b7a99",
    backgroundColor = "#f7f5f0",
    shell           = List("/client-fastopt.js", "/app.css"),
  )

  /** Its tables live in this schema of the shared database. */
  val Schema = "distributed_discussion"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      config   <- ZIO.fromEither(DdConfig.fromEnv(sys.env, isLocal = isLocal(context)))
                    .mapError(configError)
                    .tapError(logConfigError)
      _        <- DdConfig.check(config).mapError(configError).tapError(logConfigError)
      settings <- ZIO.fromEither(DbSettings.fromEnv(sys.env)).mapError(p => configError(List(p))).tapError(logConfigError)
      pool     <- Database.pool(settings.inSchema(Schema))
      _        <- Database.migrate(pool, Schema)
      _        <- ZIO.logInfo(s"Audio is kept in ${config.audioDir}")
      env      <- services.build.provideSomeLayer[Scope](ZLayer.succeed(pool) ++ ZLayer.succeed(config))
      _        <- ZIO.succeed {
                    inviteOpen = token =>
                      (for
                        link       <- env.get[InviteLinkRepo].findByToken(token)
                        discussion <- ZIO.foreach(link)(l => env.get[DiscussionRepo].findById(l.discussionId))
                      yield discussion.flatten.exists(d => !Set("closed", "published").contains(d.status))).orElseSucceed(false)
                  }
    yield Api.routes.provideEnvironment(env) ++ web.routes

  private def isLocal(context: AppContext) =
    val host = java.net.URI(context.publicUrl).getHost
    host == "localhost" || host.endsWith(".localhost")

  private def configError(problems: List[String]) =
    IllegalStateException(s"DistributedDiscussion settings: ${problems.mkString("; ")}")

  private def logConfigError(e: Throwable) =
    ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage", "dd-config")

  private val services =
    ZLayer.makeSome[javax.sql.DataSource & DdConfig, Api.Env](
      Repositories.participantLayer,
      Repositories.discussionLayer,
      Repositories.segmentLayer,
      Repositories.inviteLinkLayer,
      Repositories.discussionParticipantLayer,
      AudioStorage.layer,
      TalkingStick.layer,
      AudioProcessorConfig.layer,
      AudioProcessor.layer,
      EpisodeStorageConfig.layer,
      EpisodeService.layer,
    )
