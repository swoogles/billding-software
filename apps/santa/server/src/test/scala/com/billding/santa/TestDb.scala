package com.billding.santa

import com.billding.platform.db.{Database, DbSettings}
import zio.*

import java.sql.DriverManager
import javax.sql.DataSource

/** A throwaway database in the local Postgres (localhost:5432, as the current user, or
  * SANTA_TEST_DB_USER / SANTA_TEST_DB_PASSWORD), migrated, and dropped afterwards.
  */
object TestDb:
  private val user     = sys.env.getOrElse("SANTA_TEST_DB_USER", sys.props.getOrElse("user.name", "postgres"))
  private val password = sys.env.getOrElse("SANTA_TEST_DB_PASSWORD", "")
  private def url(db: String) = s"jdbc:postgresql://localhost:5432/$db"

  /** Whether there's a Postgres to test against; the database specs are skipped without one. */
  lazy val available: Boolean =
    scala.util.Try(DriverManager.getConnection(url("postgres"), user, password).close()).isSuccess

  private def admin(sql: String): Task[Unit] =
    ZIO.attemptBlocking {
      val c = DriverManager.getConnection(url("postgres"), user, password)
      try c.createStatement().execute(sql) finally c.close()
    }.unit

  val pool: ZIO[Scope, Throwable, DataSource] =
    for
      name <- Random.nextUUID.map(u => s"santa_test_${u.toString.take(8)}")
      _    <- ZIO.acquireRelease(admin(s"CREATE DATABASE $name"))(_ => admin(s"DROP DATABASE IF EXISTS $name WITH (FORCE)").orDie)
      ds   <- Database.pool(DbSettings(url(name), user, password).inSchema(SantaApp.Schema))
      _    <- Database.migrate(ds, SantaApp.Schema)
    yield ds
