package co.wtf.openspaces.db

import com.billding.platform.db.{Database, DbSettings}
import org.flywaydb.core.Flyway
import zio.*

import javax.sql.DataSource

/** OpenSpaces' tables: the shared database's pool (platform/db: DATABASE_URL, or DB_* locally),
  * with OpenSpaces' own migrations. Its tables stay in `public` with their own Flyway history,
  * where they were before the move into the monorepo, so nothing is copied between schemas.
  */
object DataSourceLive:
  /** A migrated DataSource. Migrations run before the DataSource is provided, so every
    * layer that reads the database waits for them. (A separate migration layer that nothing
    * depended on was built in parallel with the services, which crashed on a fresh database.)
    */
  val layer: ZLayer[Any, Throwable, DataSource] =
    ZLayer.scoped:
      for
        settings <- ZIO.fromEither(DbSettings.fromEnv(sys.env)).mapError(reason => IllegalStateException(s"openspaces settings: $reason"))
        ds       <- Database.pool(settings)
        _        <- FlywayMigration.migrate(ds)
        _        <- ZIO.logInfo("Flyway migrations completed")
      yield ds

object FlywayMigration:
  def migrate(dataSource: DataSource): Task[Unit] =
    ZIO.attemptBlocking:
      Flyway
        .configure()
        .dataSource(dataSource)
        .locations("classpath:db/migration")
        .load()
        .migrate()
      ()
