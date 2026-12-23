package com.billding.dd

import com.billding.dd.audio.*
import com.billding.dd.db.*
import com.billding.dd.stick.*
import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, FileStore, HostedApp, ObjectStore}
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
      bucket   <- context.setting(ObjectStore.fromEnv(context.env)).map(_.map(c =>
                    FileStore.bucket(ObjectStore(c, if context.isLocal then "local/discuss" else "discuss"))))
      onDisk    = FileStore.folder(config.audioDir)
      _        <- bucket.fold(context.warn(s"distributeddiscussion: no bucket (fly storage create); recordings are kept in ${config.audioDir}"))(
                    moveRecordings(SegmentRepoLive(pool), onDisk, _).forkScoped.unit)
      app      <- build(pool, config, bucket.fold(onDisk)(FileStore.moving(_, onDisk)))
    yield app

  /** Recordings were on the volume until December 2026. Each goes to the bucket once; the volume keeps its copy. */
  private[dd] def moveRecordings(segments: SegmentRepo, disk: FileStore, bucket: FileStore): UIO[Unit] =
    segments.all.flatMap { all =>
      val keys = all.flatMap(s => List(s.storageKey, AudioKeys.processed(s.discussionId, s.id))) ++ all.map(_.discussionId).distinct.map(AudioKeys.draft)
      FileStore.copyMissing(keys.map(k => k -> AudioKeys.typeOf(k)), disk, bucket).map(_ -> keys.size)
    }.foldZIO(
      // They're still read from the volume, and the next start tries again.
      e => ZIO.logWarning(s"Copying recordings to the bucket failed: ${e.getMessage}"),
      (copied, all) => ZIO.logInfo(s"Recordings are in the bucket: $all files, $copied of them copied there now"),
    ) @@ ZIOAspect.annotated("stage", "dd-audio-move")

  /** How often it looks for recordings the Blood version was sent. */
  private val LookEvery = 10.seconds

  /** The page and its API, over a migrated database. */
  def build(pool: javax.sql.DataSource, config: DdConfig, files: FileStore): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      env      <- services.build.provideSomeLayer[Scope](ZLayer.succeed(pool) ++ ZLayer.succeed(config) ++ ZLayer.succeed(files))
      _        <- ZIO.succeed {
                    inviteOpen = token =>
                      (for
                        link       <- env.get[InviteLinkRepo].findByToken(token)
                        discussion <- ZIO.foreach(link)(l => env.get[DiscussionRepo].findById(l.discussionId))
                      yield discussion.flatten.exists(d => !Set("closed", "published").contains(d.status))).orElseSucceed(false)
                  }
      _        <- env.get[EpisodeService].catchUp
                    .catchAll(e => ZIO.logWarning(s"Looking for recordings failed: ${e.getMessage}") @@ ZIOAspect.annotated("stage", "dd-audio-look"))
                    .repeat(Schedule.spaced(LookEvery)).forkScoped
    yield Api.routes.provideEnvironment(env) ++ web.routes


  private val services =
    ZLayer.makeSome[javax.sql.DataSource & DdConfig & FileStore, Api.Env](
      Repositories.participantLayer,
      Repositories.discussionLayer,
      Repositories.segmentLayer,
      Repositories.inviteLinkLayer,
      Repositories.discussionParticipantLayer,
      TalkingStick.layer,
      ZLayer(com.billding.platform.hosting.LiveUpdates.make[java.util.UUID, Changed]),
      AudioProcessorConfig.layer,
      AudioProcessor.layer,
      EpisodeService.layer,
    )
