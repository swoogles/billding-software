package com.billding.dd

import com.billding.dd.audio.*
import com.billding.dd.db.*
import com.billding.dd.stick.*
import com.billding.dd.storage.*
import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp}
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
  override val agentReads = List(
    AppRead.get("my_discussions", "My discussions, recording counts and durations.", "/api/discussions"),
    AppRead.byId("get_discussion", "Discussion status by id from my_discussions.")(id => s"/api/discussions/$id"),
  )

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
  )

  /** Its tables live in this schema of the shared database. */
  val Schema = "distributed_discussion"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      config   <- context.setting(DdConfig.fromEnv(context.env, isLocal = context.isLocal).left.map(_.mkString("; ")))
      _        <- DdConfig.check(config).either.flatMap(checked => context.setting(checked.left.map(_.mkString("; "))))
      pool     <- context.database(Schema)
      _        <- ZIO.logInfo(s"Audio is kept in ${config.audioDir}")
      app      <- build(pool, config)
    yield app

  /** The page and its API, over a migrated database. */
  def build(pool: javax.sql.DataSource, config: DdConfig): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      env      <- services.build.provideSomeLayer[Scope](ZLayer.succeed(pool) ++ ZLayer.succeed(config))
      _        <- ZIO.succeed {
                    inviteOpen = token =>
                      (for
                        link       <- env.get[InviteLinkRepo].findByToken(token)
                        discussion <- ZIO.foreach(link)(l => env.get[DiscussionRepo].findById(l.discussionId))
                      yield discussion.flatten.exists(d => !Set("closed", "published").contains(d.status))).orElseSucceed(false)
                  }
    yield Api.routes.provideEnvironment(env) ++ web.routes


  private val services =
    ZLayer.makeSome[javax.sql.DataSource & DdConfig, Api.Env](
      Repositories.participantLayer,
      Repositories.discussionLayer,
      Repositories.segmentLayer,
      Repositories.inviteLinkLayer,
      Repositories.discussionParticipantLayer,
      AudioStorage.layer,
      TalkingStick.layer,
      ZLayer(com.billding.platform.hosting.LiveUpdates.make[java.util.UUID, Changed]),
      AudioProcessorConfig.layer,
      AudioProcessor.layer,
      EpisodeStorageConfig.layer,
      EpisodeService.layer,
    )
