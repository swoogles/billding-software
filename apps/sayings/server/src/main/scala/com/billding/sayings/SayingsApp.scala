package com.billding.sayings

import com.billding.platform.text.*
import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, FileStore, HostedApp, ObjectStore, Running}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

import java.nio.file.{Files, Path, Paths}
import scala.util.Try

/** The funny and sweet things kids say, written down by their families, at sayings.<domain>.
  * Families are made here, not by the sign-in service: anyone signed in can open it, but sees only
  * the families they've been invited into (and what those families have chosen to see of others').
  */
object SayingsApp extends HostedApp:
  val name      = "sayings"
  val subdomain = "sayings"
  override val title       = "Sayings"
  override val description = "The funny and sweet things your kids say"
  val access    = Access.SignedIn
  override val agentTools = SayingsTools.all
  override val agentReads = List(
    AppRead.get("my_families", "My family IDs, names and saying counts.", "/api/families"),
    AppRead.byId("list_sayings", "Sayings for a family id from my_families.")(id => s"/api/families/$id/entries"),
  )
  // People in the family group can start a family without an invite, and join ours automatically.
  override val grantGroups: Set[String] = Set("family")
  override val grantGives  = "Lets them start a family (anyone signed in can join one by invite)"

  /** Installable, so a saying can be written down from the Home Screen the moment it's said. */
  val web = WebApp(
    folder          = "sayings",
    name            = "Sayings",
    shortName       = "Sayings",
    description     = "The funny and sweet things your kids say.",
    themeColor      = "#7a4bd1",
    backgroundColor = "#f6f4fa",
  )

  val Schema = "sayings"

  /** The founding family's sayings, for other apps in the host to read (TRMNL's saying of the day):
    * a random one, or None when there are none yet.
    */
  val founding = Running[UIO[Option[Entry]]]()

  /** Set once the app is up: its invites, for email sign-in. */
  @volatile private var invites: Option[FamilyStore] = None

  /** Someone opening a live invite link (/invite/<token>) may get an email sign-in link. */
  override def welcomesByEmail(email: String, path: String): UIO[Boolean] =
    (path, invites) match
      case (s"/invite/$token", Some(store)) =>
        Clock.instant.flatMap(now => store.invite(token).map(_.exists(i => i.usedAt.isEmpty && i.expiresAt.isAfter(now)))).orElseSucceed(false)
      case _ => ZIO.succeed(false)

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      dir      <- context.setting(dataDir(context.env, context.isLocal))
      _        <- ZIO.attemptBlocking {
                    Files.createDirectories(dir)
                    Files.delete(Files.createTempFile(dir, ".write-check", ""))
                  }.either.flatMap(written => context.setting(written.left.map(e => s"SAYINGS_DIR $dir isn't a writable directory: ${e.getMessage}")))
      _        <- context.setting(Either.cond(
                    !(context.env.get("SAYINGS_BIRTHDATE").exists(_.trim.nonEmpty) && birthDate(context.env).isEmpty),
                    (), "SAYINGS_BIRTHDATE must be a date like 2020-01-31"))
      pool     <- context.database(Schema)
      families  = FamilyStore(pool)
      _        <- ZIO.succeed { invites = Some(families) }
      adopted  <- families.adoptOrphans(
                    sys.env.setting("SAYINGS_FAMILY_NAME").getOrElse("Our family"),
                    childName(sys.env).map(n => (n, birthDate(sys.env))),
                  )
      _        <- adopted.fold(ZIO.unit)((entries, members) =>
                    ZIO.logInfo(s"Moved $entries sayings from before families into the founding family; $members member(s) added") @@
                      ZIOAspect.annotated("stage", "sayings-migrate")
                  )
      bucket   <- context.setting(ObjectStore.fromEnv(context.env)).map(_.map(c =>
                    FileStore.bucket(ObjectStore(c, if context.isLocal then "local/sayings" else "sayings"))))
      onDisk    = FileStore.folder(dir)
      store     = SayingsStore(pool, bucket.fold(onDisk)(FileStore.moving(_, onDisk)))
      _        <- bucket.fold(context.warn(s"sayings: no bucket (fly storage create); photos are kept in $dir/photos"))(movePhotos(store, onDisk, _).forkScoped.unit)
      _        <- founding.started(
                    families.founding.flatMap(_.fold(ZIO.none)(id => store.random(List(id), None)))
                      .tapError(e => ZIO.logWarning(s"A saying for another app failed: ${e.getMessage}") @@ ZIOAspect.annotated("stage", "sayings-founding"))
                      .orElseSucceed(None)
                  )
    yield Api(store, families, context.publicUrl).routes

  /** Photos were on the volume until December 2026. Each goes to the bucket once; the volume keeps its copy. */
  private def movePhotos(store: SayingsStore, disk: FileStore, bucket: FileStore): UIO[Unit] =
    store.photoFiles.flatMap(all => FileStore.copyMissing(all, disk, bucket).map(_ -> all.size)).foldZIO(
      // They're still read from the volume, and the next start tries again.
      e => ZIO.logWarning(s"Copying photos to the bucket failed: ${e.getMessage}"),
      (copied, all) => ZIO.logInfo(s"Sayings photos are in the bucket: $all, $copied of them copied there now"),
    ) @@ ZIOAspect.annotated("stage", "sayings-photos-move")

  /** SAYINGS_DIR: where photos live without a bucket, and where they were before it. Required in production, where it must be on the persistent
    * volume; locally it defaults to ~/.billding/sayings.
    */
  def dataDir(env: Map[String, String], isLocal: Boolean): Either[String, Path] =
    env.setting("SAYINGS_DIR") match
      case Some(d) => Try(Paths.get(d)).toOption.filter(_.isAbsolute).toRight(s"SAYINGS_DIR must be an absolute path, not $d")
      case None if isLocal => Right(Paths.get(java.lang.System.getProperty("user.home"), ".billding", "sayings"))
      case None => Left("SAYINGS_DIR is not set: point it at the persistent volume that holds the photos")

  /** SAYINGS_CHILD_NAME and SAYINGS_BIRTHDATE (YYYY-MM-DD): the first kid of the founding family,
    * used once, when the sayings from before families move in. Kids live in the database after
    * that; these are secrets rather than code because the repo is public.
    */
  def birthDate(env: Map[String, String]): Option[java.time.LocalDate] =
    env.get("SAYINGS_BIRTHDATE").map(_.trim).flatMap(d => Try(java.time.LocalDate.parse(d)).toOption)

  def childName(env: Map[String, String]): Option[String] = env.setting("SAYINGS_CHILD_NAME")


/** Sayings' old address, from when it was only our family's: forwards every path to the new one,
  * so bookmarks and installed copies keep working.
  */
object SayingsOldAddress extends HostedApp:
  val name      = "sayings-old-address"
  val subdomain = "sayings.family"
  val access    = Access.Public
  override val listed = false

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    val target = context.publicUrl.replace("://sayings.family.", "://sayings.")
    ZIO.succeed(
      Routes(
        RoutePattern.any -> handler((request: Request) =>
          val query = request.url.queryParams.encode
          Response.redirect(URL.decode(s"$target${request.url.path.encode}$query").toOption.getOrElse(URL.root), isPermanent = true)
        )
      )
    )
