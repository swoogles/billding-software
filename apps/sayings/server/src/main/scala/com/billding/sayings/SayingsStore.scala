package com.billding.sayings

import zio.*

import java.nio.file.{Files, Path}
import java.sql.{Connection, Timestamp}
import java.time.Instant
import java.util.UUID
import javax.sql.DataSource

final case class Photo(id: UUID, entryId: UUID, contentType: String)

final case class Entry(
  id: UUID,
  text: String,
  authorEmail: String,
  authorName: String,
  createdAt: Instant,
  photos: List[Photo],
)

/** A photo arriving with a new entry: its bytes and type. */
final case class NewPhoto(contentType: String, bytes: Array[Byte])

/** Entries in the `sayings` schema; photo files under `<dir>/photos`, named by id. */
final class SayingsStore(ds: DataSource, dir: Path):
  private val photoDir = dir.resolve("photos")

  private def withConnection[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause => ZIO.logErrorCause("Sayings query failed", cause) @@ ZIOAspect.annotated("stage", s"sayings-$stage"))

  def all: Task[List[Entry]] =
    withConnection("list") { c =>
      val photos =
        val rs = c.createStatement().executeQuery("SELECT id, entry_id, content_type FROM photos ORDER BY created_at, id")
        val b  = List.newBuilder[Photo]
        while rs.next() do b += Photo(rs.getObject(1, classOf[UUID]), rs.getObject(2, classOf[UUID]), rs.getString(3))
        b.result().groupBy(_.entryId)
      val rs = c.createStatement().executeQuery(
        "SELECT id, text, author_email, author_name, created_at FROM entries ORDER BY created_at DESC, id"
      )
      val b = List.newBuilder[Entry]
      while rs.next() do
        val id = rs.getObject(1, classOf[UUID])
        b += Entry(id, rs.getString(2), rs.getString(3), rs.getString(4), rs.getTimestamp(5).toInstant, photos.getOrElse(id, Nil))
      b.result()
    }

  /** Saves the entry and its photos; the photo files are written before the rows that name them. */
  def add(text: String, authorEmail: String, authorName: String, at: Instant, photos: List[NewPhoto], source: Option[String] = None): Task[Option[UUID]] =
    for
      entryId <- ZIO.succeed(UUID.randomUUID())
      saved   <- ZIO.foreach(photos)(p => writePhoto(p.bytes).map(id => Photo(id, entryId, p.contentType)))
      created <- withConnection("add") { c =>
                   c.setAutoCommit(false)
                   try
                     val s = c.prepareStatement(
                       """INSERT INTO entries (id, text, author_email, author_name, created_at, source) VALUES (?, ?, ?, ?, ?, ?)
                         |ON CONFLICT (source) DO NOTHING""".stripMargin
                     )
                     s.setObject(1, entryId); s.setString(2, text); s.setString(3, authorEmail); s.setString(4, authorName)
                     s.setTimestamp(5, Timestamp.from(at)); s.setString(6, source.orNull)
                     val inserted = s.executeUpdate() == 1
                     if inserted then
                       saved.foreach { p =>
                         val ps = c.prepareStatement("INSERT INTO photos (id, entry_id, content_type) VALUES (?, ?, ?)")
                         ps.setObject(1, p.id); ps.setObject(2, p.entryId); ps.setString(3, p.contentType); ps.executeUpdate()
                       }
                     c.commit()
                     inserted
                   catch
                     case e: Throwable =>
                       c.rollback()
                       throw e
                 }
      // An import that was already there: drop the photo copies written for it.
      _       <- ZIO.unless(created)(ZIO.foreachDiscard(saved)(p => ZIO.attemptBlocking(Files.deleteIfExists(photoFile(p.id)))))
    yield Option.when(created)(entryId)

  /** Adds photos to an existing entry. */
  def addPhotos(entryId: UUID, photos: List[NewPhoto]): Task[Unit] =
    ZIO.foreachDiscard(photos) { p =>
      writePhoto(p.bytes).flatMap(id =>
        withConnection("add-photo") { c =>
          val ps = c.prepareStatement("INSERT INTO photos (id, entry_id, content_type) VALUES (?, ?, ?)")
          ps.setObject(1, id); ps.setObject(2, entryId); ps.setString(3, p.contentType); ps.executeUpdate()
        }
      )
    }

  def find(id: UUID): Task[Option[Entry]] = all.map(_.find(_.id == id))

  def delete(id: UUID): Task[Unit] =
    for
      photoIds <- withConnection("delete") { c =>
                    val q = c.prepareStatement("SELECT id FROM photos WHERE entry_id = ?")
                    q.setObject(1, id)
                    val rs  = q.executeQuery()
                    val ids = List.newBuilder[UUID]
                    while rs.next() do ids += rs.getObject(1, classOf[UUID])
                    val d = c.prepareStatement("DELETE FROM entries WHERE id = ?")
                    d.setObject(1, id); d.executeUpdate()
                    ids.result()
                  }
      _        <- ZIO.foreachDiscard(photoIds)(p => ZIO.attemptBlocking(Files.deleteIfExists(photoFile(p))))
    yield ()

  def photo(id: UUID): Task[Option[(String, Array[Byte])]] =
    withConnection("photo") { c =>
      val q = c.prepareStatement("SELECT content_type FROM photos WHERE id = ?")
      q.setObject(1, id)
      val rs = q.executeQuery()
      Option.when(rs.next())(rs.getString(1))
    }.flatMap {
      case None              => ZIO.none
      case Some(contentType) => ZIO.attemptBlocking(Option.when(Files.exists(photoFile(id)))((contentType, Files.readAllBytes(photoFile(id)))))
    }

  private def photoFile(id: UUID): Path = photoDir.resolve(id.toString)

  private def writePhoto(bytes: Array[Byte]): Task[UUID] =
    ZIO.attemptBlocking {
      Files.createDirectories(photoDir)
      val id = UUID.randomUUID()
      Files.write(photoFile(id), bytes)
      id
    }
