package com.billding.platform.testkit

import com.billding.platform.db.{Database, DbSettings}
import zio.*

import java.sql.DriverManager
import javax.sql.DataSource

/** For any app's tests: a throwaway database in the local Postgres (localhost:5432, as the
  * current user, or TEST_DB_USER / TEST_DB_PASSWORD), with the app's schema migrated, dropped
  * afterwards. Comes with `platformTestkit % Test`.
  */
object TestDatabase:
  private val user     = sys.env.getOrElse("TEST_DB_USER", sys.props.getOrElse("user.name", "postgres"))
  private val password = sys.env.getOrElse("TEST_DB_PASSWORD", "")
  private def url(db: String) = s"jdbc:postgresql://localhost:5432/$db"

  /** sbt runs every project's tests in one JVM, each in its own class loader, and DriverManager
    * only hands out drivers the caller's loader can see: register this loader's own copy.
    */
  private def connect(db: String) =
    DriverManager.registerDriver(org.postgresql.Driver())
    DriverManager.getConnection(url(db), user, password)

  /** Whether there's a Postgres to test against; database specs skip themselves without one. */
  lazy val available: Boolean =
    scala.util.Try(connect("postgres").close()).isSuccess

  private def admin(sql: String): Task[Unit] =
    ZIO.attemptBlocking {
      val c = connect("postgres")
      try c.createStatement().execute(sql) finally c.close()
    }.unit

  def pool(schema: String): ZIO[Scope, Throwable, DataSource] =
    for
      // The JVM's UUID, not ZIO's Random: under ZIO Test that is seeded the same in every suite,
      // so two suites running at once (an app's own tests and its e2e) asked for one database.
      name <- ZIO.succeed(java.util.UUID.randomUUID()).map(u => s"test_${schema}_${u.toString.take(8)}")
      _    <- ZIO.acquireRelease(admin(s"CREATE DATABASE $name"))(_ => admin(s"DROP DATABASE IF EXISTS $name WITH (FORCE)").orDie)
      ds   <- Database.pool(DbSettings(url(name), user, password).inSchema(schema))
      _    <- Database.migrate(ds, schema)
    yield ds
