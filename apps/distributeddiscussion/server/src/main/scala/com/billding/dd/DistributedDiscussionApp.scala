package com.billding.dd

import com.billding.dd.audio.*
import com.billding.dd.db.*
import com.billding.dd.stick.*
import com.billding.dd.storage.*
import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, AppContext, HostedApp}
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
    yield Api.routes.provideEnvironment(env)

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
