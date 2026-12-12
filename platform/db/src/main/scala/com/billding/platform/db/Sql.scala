package com.billding.platform.db

import zio.*

import java.sql.Connection
import javax.sql.DataSource

/** Plain JDBC for an app's store: a pooled connection on a blocking thread, returned when done,
  * and any failure logged with stage `<app>-<stage>` so the log says which query broke.
  *
  * {{{
  * final class RecipeStore(ds: DataSource):
  *   private val db = Sql(ds, "feasts")
  *   def all: Task[List[Recipe]] = db("all") { c => ... }
  *   def save(r: Recipe): Task[Unit] = db.tx("save") { c => ... }   // all or nothing
  * }}}
  */
final class Sql(ds: DataSource, app: String):
  /** Runs `f` with a connection. */
  def apply[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause =>
      ZIO.logErrorCause(s"$app query failed at $stage", cause) @@ ZIOAspect.annotated("stage" -> s"$app-$stage", "app" -> app)
    )

  /** Runs `f` in a transaction: committed if it returns, rolled back if it throws. */
  def tx[A](stage: String)(f: Connection => A): Task[A] =
    apply(stage) { c =>
      c.setAutoCommit(false)
      try
        val a = f(c)
        c.commit()
        a
      catch
        case e: Throwable =>
          c.rollback()
          throw e
      finally c.setAutoCommit(true)
    }
