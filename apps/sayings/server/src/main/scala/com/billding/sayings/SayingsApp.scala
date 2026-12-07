package com.billding.sayings

import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import zio.*
import zio.http.*

import java.nio.file.{Files, Path, Paths}
import scala.util.Try

/** Things Morgan says, written down by her parents, at sayings.family.<domain>. Replaces an
  * email thread: one entry per saying, with who wrote it, when, and any photos.
  */
object SayingsApp extends HostedApp:
  val name      = "sayings"
  val subdomain = "sayings.family"
  override val title       = "Morgan's sayings"
  override val description = "The funny and sweet things Morgan says"
  val access    = Access.Members(Set("family"))

  val Schema = "sayings"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      dir      <- ZIO.fromEither(dataDir(sys.env, isLocal(context))).mapError(configError).tapError(logConfigError)
      _        <- ZIO.attemptBlocking {
                    Files.createDirectories(dir)
                    Files.delete(Files.createTempFile(dir, ".write-check", ""))
                  }.mapError(e => configError(s"SAYINGS_DIR $dir isn't a writable directory: ${e.getMessage}")).tapError(logConfigError)
      _        <- ZIO.fail(configError("SAYINGS_BIRTHDATE must be a date like 2020-01-31"))
                    .when(sys.env.get("SAYINGS_BIRTHDATE").exists(_.trim.nonEmpty) && birthDate(sys.env).isEmpty)
                    .tapError(logConfigError)
      settings <- ZIO.fromEither(DbSettings.fromEnv(sys.env)).mapError(configError).tapError(logConfigError)
      pool     <- Database.pool(settings.inSchema(Schema))
      _        <- Database.migrate(pool, Schema)
      store     = SayingsStore(pool, dir)
      _        <- Importer.run(store, dir)
      _        <- ZIO.logInfo(s"Sayings photos are kept in $dir/photos")
    yield Api(store, birthDate(sys.env)).routes

  /** SAYINGS_DIR: where photos (and any import) live. Required in production, where it must be on
    * the persistent volume; locally it defaults to ~/.billding/sayings.
    */
  def dataDir(env: Map[String, String], isLocal: Boolean): Either[String, Path] =
    env.get("SAYINGS_DIR").map(_.trim).filter(_.nonEmpty) match
      case Some(d) => Try(Paths.get(d)).toOption.filter(_.isAbsolute).toRight(s"SAYINGS_DIR must be an absolute path, not $d")
      case None if isLocal => Right(Paths.get(java.lang.System.getProperty("user.home"), ".billding", "sayings"))
      case None => Left("SAYINGS_DIR is not set: point it at the persistent volume that holds the photos")

  /** SAYINGS_BIRTHDATE (YYYY-MM-DD): her birthday, so each saying can show how old she was. A
    * secret rather than code, because the repo is public. Optional: without it, no ages.
    */
  def birthDate(env: Map[String, String]): Option[java.time.LocalDate] =
    env.get("SAYINGS_BIRTHDATE").map(_.trim).flatMap(d => Try(java.time.LocalDate.parse(d)).toOption)

  private def isLocal(context: AppContext) =
    val host = java.net.URI(context.publicUrl).getHost
    host == "localhost" || host.endsWith(".localhost")

  private def configError(problem: String) = IllegalStateException(s"Sayings settings: $problem")

  private def logConfigError(e: Throwable) = ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage", "sayings-config")
