package com.billding.platform.db

import com.augustnagro.magnum
import com.augustnagro.magnum.{DbCon, DbTx}
import zio.*

import java.sql.Connection
import javax.sql.DataSource

/** An app's store's way to the database: a pooled connection on a blocking thread, returned when
  * done, and any failure logged with stage `<app>-<stage>` so the log says which query broke.
  *
  * Queries are Magnum's `sql"..."` (with [[Pg]]'s codecs for JSONB, `text[]` and timestamps):
  * {{{
  * final class RecipeStore(ds: DataSource):
  *   private val db = Sql(ds, "feasts")
  *   def all: Task[List[Recipe]] = db.connect("all")(sql"SELECT ... FROM recipes".query[RecipeRow].run().map(_.recipe))
  *   def save(r: Recipe): Task[Unit] = db.transact("save") { ... }   // all or nothing
  * }}}
  * `apply` and `tx` hand over the plain JDBC connection, for stores not moved to Magnum yet.
  */
final class Sql(ds: DataSource, app: String):
  private def logged[A](stage: String)(effect: Task[A]): Task[A] =
    effect.tapErrorCause(cause =>
      ZIO.logErrorCause(s"$app query failed at $stage", cause) @@ ZIOAspect.annotated("stage" -> s"$app-$stage", "app" -> app)
    )

  /** Runs Magnum queries on one connection. */
  def connect[A](stage: String)(f: DbCon ?=> A): Task[A] =
    logged(stage)(ZIO.attemptBlocking(magnum.connect(ds)(f)))

  /** Runs Magnum queries in a transaction: committed if `f` returns, rolled back if it throws. */
  def transact[A](stage: String)(f: DbTx ?=> A): Task[A] =
    logged(stage)(ZIO.attemptBlocking(magnum.transact(ds)(f)))

  /** Runs `f` with a plain JDBC connection. */
  def apply[A](stage: String)(f: Connection => A): Task[A] =
    logged(stage)(ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    })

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
