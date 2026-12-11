package com.billding.dance

import zio.*

import java.sql.{Connection, ResultSet}
import java.time.Instant
import java.util.UUID
import javax.sql.DataSource

final case class StoredPiece(
  id: UUID,
  title: String,
  body: String,
  version: Int,
  updatedBy: String,
  updatedAt: Instant,
)

/** Pieces in the `dance` schema. Deleting only hides a piece (deleted_at), so a slip can be undone
  * by hand in the database.
  */
final class PieceStore(ds: DataSource):
  private def withConnection[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause => ZIO.logErrorCause("Dance query failed", cause) @@ ZIOAspect.annotated("stage", s"dance-$stage"))

  private val Columns = "id, title, body::text, version, updated_by, updated_at"

  private def read(rs: ResultSet): StoredPiece =
    StoredPiece(rs.getObject(1, classOf[UUID]), rs.getString(2), rs.getString(3), rs.getInt(4), rs.getString(5), rs.getTimestamp(6).toInstant)

  private def many(rs: ResultSet): List[StoredPiece] =
    val b = List.newBuilder[StoredPiece]
    while rs.next() do b += read(rs)
    b.result()

  /** Every piece, most recently changed first. */
  def all: Task[List[StoredPiece]] =
    withConnection("list") { c =>
      many(c.prepareStatement(s"SELECT $Columns FROM pieces WHERE deleted_at IS NULL ORDER BY updated_at DESC, id").executeQuery())
    }

  def get(id: UUID): Task[Option[StoredPiece]] =
    withConnection("get") { c =>
      val q = c.prepareStatement(s"SELECT $Columns FROM pieces WHERE id = ? AND deleted_at IS NULL")
      q.setObject(1, id)
      many(q.executeQuery()).headOption
    }

  def create(id: UUID, title: String, body: String, by: String): Task[StoredPiece] =
    withConnection("create") { c =>
      val q = c.prepareStatement(
        s"INSERT INTO pieces (id, title, body, created_by, updated_by) VALUES (?, ?, ?::jsonb, ?, ?) RETURNING $Columns")
      q.setObject(1, id); q.setString(2, title); q.setString(3, body); q.setString(4, by); q.setString(5, by)
      val rs = q.executeQuery(); rs.next(); read(rs)
    }

  /** Saves over version `base`. Left(current) when someone else saved since then; None when the
    * piece is gone.
    */
  def update(id: UUID, base: Int, title: String, body: String, by: String): Task[Option[Either[StoredPiece, StoredPiece]]] =
    withConnection("update") { c =>
      val q = c.prepareStatement(
        s"""UPDATE pieces SET title = ?, body = ?::jsonb, version = version + 1, updated_by = ?, updated_at = now()
           |WHERE id = ? AND version = ? AND deleted_at IS NULL RETURNING $Columns""".stripMargin)
      q.setString(1, title); q.setString(2, body); q.setString(3, by); q.setObject(4, id); q.setInt(5, base)
      many(q.executeQuery()).headOption match
        case Some(saved) => Some(Right(saved))
        case None =>
          val g = c.prepareStatement(s"SELECT $Columns FROM pieces WHERE id = ? AND deleted_at IS NULL")
          g.setObject(1, id)
          many(g.executeQuery()).headOption.map(Left(_))
    }

  def delete(id: UUID, by: String): Task[Boolean] =
    withConnection("delete") { c =>
      val q = c.prepareStatement("UPDATE pieces SET deleted_at = now(), updated_by = ? WHERE id = ? AND deleted_at IS NULL")
      q.setString(1, by); q.setObject(2, id)
      q.executeUpdate() == 1
    }
