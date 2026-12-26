package com.billding.platform.db

import com.billding.platform.text.*
import com.zaxxer.hikari.{HikariConfig, HikariDataSource}
import org.flywaydb.core.Flyway
import zio.*

import javax.sql.DataSource
import scala.util.Try

/** Where the shared Postgres database is. Every app keeps its tables in a schema of its own. */
final case class DbSettings(jdbcUrl: String, user: String, password: String, schema: Option[String] = None):
  /** The same database, with unqualified table names resolving to `schema`, for an app whose SQL
    * doesn't name its schema. Its pool then only ever sees that app's tables.
    *
    * Set with `SET search_path` on each new connection, not the JDBC `currentSchema` parameter:
    * Neon's proxy drops that startup parameter, so queries silently went to `public`.
    */
  def inSchema(schema: String): DbSettings =
    require(schema.matches("[a-z_][a-z0-9_]*"), s"not a plain schema name: $schema")
    copy(schema = Some(schema))

  override def toString = s"DbSettings($jdbcUrl, user=$user, password=<${password.length} chars>)"

object DbSettings:
  /** DATABASE_URL (`postgres://user:pass@host[:port]/db[?params]`, as Neon and Fly hand out), or
    * for local development DB_HOST, DB_PORT, DB_NAME, DB_USER and DB_PASSWORD. Errors name the
    * variable and never include its value, which holds a password.
    */
  def fromEnv(env: Map[String, String]): Either[String, DbSettings] =
    env.setting("DATABASE_URL") match
      case Some(url) => parseDatabaseUrl(url).left.map(reason => s"DATABASE_URL: $reason")
      case None =>
        Right(DbSettings(
          jdbcUrl  = s"jdbc:postgresql://${env.getOrElse("DB_HOST", "localhost").trim}:${env.getOrElse("DB_PORT", "5432").trim}/${env.getOrElse("DB_NAME", "billding").trim}",
          user     = env.getOrElse("DB_USER", "postgres").trim,
          password = env.getOrElse("DB_PASSWORD", ""),
        ))

  def parseDatabaseUrl(url: String): Either[String, DbSettings] =
    def decode(value: String) = java.net.URLDecoder.decode(value, java.nio.charset.StandardCharsets.UTF_8)
    for
      uri         <- Try(java.net.URI(url)).toEither.left.map(_ => "not a valid URI")
      _           <- Either.cond(Set("postgres", "postgresql").contains(Option(uri.getScheme).getOrElse("")), (),
                       "scheme must be postgres:// or postgresql://")
      host        <- Option(uri.getHost).filter(_.nonEmpty).toRight("missing host")
      database    <- Option(uri.getRawPath).map(_.stripPrefix("/")).filter(_.nonEmpty).toRight("missing database name")
      userInfo    <- Option(uri.getRawUserInfo).toRight("missing user and password")
      credentials <- userInfo.split(":", 2) match
                       case Array(u, p) => Right((decode(u), decode(p)))
                       case _           => Left("missing password")
    yield
      val port  = if uri.getPort == -1 then 5432 else uri.getPort
      val query = Option(uri.getRawQuery).filter(_.nonEmpty).fold("")(q => s"?$q")
      DbSettings(s"jdbc:postgresql://$host:$port/$database$query", credentials._1, credentials._2)

/** What an app calls at startup to get its tables: `context.database("feasts")`. */
extension (context: com.billding.platform.hosting.AppContext)
  /** The shared database (DATABASE_URL, or DB_* locally), with unqualified names resolving to
    * `schema` and its migrations from `classpath:db/<schema>` applied. Closed with the scope.
    */
  def database(schema: String): ZIO[Scope, Throwable, DataSource] =
    for
      settings <- context.setting(DbSettings.fromEnv(context.env))
      pool     <- Database.pool(settings.inSchema(schema))
      _        <- Database.migrate(pool, schema)
    yield pool

object Database:
  /** A small connection pool that drains to zero when idle, so a scale-to-zero database (Neon
    * suspends after 5 idle minutes) can suspend. Closed when the scope closes.
    */
  def pool(settings: DbSettings): ZIO[Scope, Throwable, DataSource] =
    ZIO.acquireRelease(ZIO.attemptBlocking {
      val config = HikariConfig()
      config.setJdbcUrl(settings.jdbcUrl)
      config.setUsername(settings.user)
      config.setPassword(settings.password)
      config.setMaximumPoolSize(5)
      config.setMinimumIdle(0)
      config.setIdleTimeout(120000)
      config.setKeepaliveTime(0)
      config.setMaxLifetime(1800000)
      settings.schema.foreach(schema => config.setConnectionInitSql(s"SET search_path TO $schema"))
      // A suspended database takes a moment to wake on the first query.
      config.setConnectionTimeout(30000)
      HikariDataSource(config)
    })(ds => ZIO.succeed(ds.close()))
      .tapErrorCause(cause =>
        ZIO.logErrorCause("Could not open the database pool", cause)
          @@ ZIOAspect.annotated("stage", "db-connect") @@ ZIOAspect.annotated("jdbcUrl", settings.jdbcUrl.takeWhile(_ != '?'))
      )

  /** Migrates one app's schema from `classpath:db/<schema>`. Each schema keeps its own Flyway
    * history table, so apps' migrations never interfere, and they can share a database.
    * With MIGRATIONS_OWNER=blood the Blood version's runner owns them (its `/app/migrate up` release
    * command, on the same history tables), so this applies nothing: two runners take different locks.
    */
  def migrate(dataSource: DataSource, schema: String): Task[Unit] =
    if sys.env.get("MIGRATIONS_OWNER").contains("blood") then
      ZIO.logInfo(s"Schema $schema is migrated by the Blood version") @@ ZIOAspect.annotated("stage", "db-migrate")
    else migrateHere(dataSource, schema)

  private def migrateHere(dataSource: DataSource, schema: String): Task[Unit] =
    ZIO.attemptBlocking {
      Flyway.configure()
        .dataSource(dataSource)
        .schemas(schema)
        .defaultSchema(schema)
        .createSchemas(true)
        .locations(s"classpath:db/$schema")
        .load()
        .migrate()
    }.tapErrorCause(cause =>
      ZIO.logErrorCause(s"Migrating schema $schema failed", cause)
        @@ ZIOAspect.annotated("stage", "db-migrate") @@ ZIOAspect.annotated("schema", schema)
    ) *> ZIO.logInfo(s"Schema $schema is migrated")
