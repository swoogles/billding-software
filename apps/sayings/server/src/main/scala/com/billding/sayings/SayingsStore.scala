package com.billding.sayings

import zio.*

import java.nio.file.{Files, Path}
import java.sql.{Connection, ResultSet, Timestamp}
import java.time.Instant
import java.util.UUID
import javax.sql.DataSource

final case class Photo(id: UUID, entryId: UUID, contentType: String)

final case class Entry(
  id: UUID,
  familyId: UUID,
  childId: Option[UUID],
  text: String,
  authorEmail: String,
  authorName: String,
  createdAt: Instant,
  photos: List[Photo],
)

/** A photo arriving with a new entry: its bytes and type. */
final case class NewPhoto(contentType: String, bytes: Array[Byte])

/** Entries in the `sayings` schema, each in one family; photo files under `<dir>/photos`, named by id. */
final class SayingsStore(ds: DataSource, dir: Path):
  private val photoDir = dir.resolve("photos")

  private def withConnection[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause => ZIO.logErrorCause("Sayings query failed", cause) @@ ZIOAspect.annotated("stage", s"sayings-$stage"))

  private val Columns = "id, family_id, child_id, text, author_email, author_name, created_at"

  private def entries(c: Connection, rs: ResultSet): List[Entry] =
    val found = List.newBuilder[Entry]
    while rs.next() do
      found += Entry(rs.getObject(1, classOf[UUID]), rs.getObject(2, classOf[UUID]), Option(rs.getObject(3, classOf[UUID])), rs.getString(4),
        rs.getString(5), rs.getString(6), rs.getTimestamp(7).toInstant, Nil)
    val list = found.result()
    if list.isEmpty then list
    else
      val q = c.prepareStatement("SELECT id, entry_id, content_type FROM photos WHERE entry_id = ANY (?) ORDER BY created_at, id")
      q.setArray(1, c.createArrayOf("uuid", list.map(_.id).toArray[AnyRef]))
      val prs    = q.executeQuery()
      val photos = List.newBuilder[Photo]
      while prs.next() do photos += Photo(prs.getObject(1, classOf[UUID]), prs.getObject(2, classOf[UUID]), prs.getString(3))
      val byEntry = photos.result().groupBy(_.entryId)
      list.map(e => e.copy(photos = byEntry.getOrElse(e.id, Nil)))

  /** A family's entries, newest first. */
  def all(familyId: UUID): Task[List[Entry]] =
    withConnection("list") { c =>
      val q = c.prepareStatement(s"SELECT $Columns FROM entries WHERE family_id = ? ORDER BY created_at DESC, id")
      q.setObject(1, familyId)
      entries(c, q.executeQuery())
    }

  def count(familyId: UUID): Task[Int] =
    withConnection("count") { c =>
      val q = c.prepareStatement("SELECT count(*) FROM entries WHERE family_id = ?")
      q.setObject(1, familyId)
      val rs = q.executeQuery()
      rs.next()
      rs.getInt(1)
    }

  /** One entry at random from these families, other than `not` when there's another. */
  def random(familyIds: List[UUID], not: Option[UUID]): Task[Option[Entry]] =
    withConnection("random") { c =>
      val q = c.prepareStatement(
        s"""SELECT $Columns FROM entries WHERE family_id = ANY (?)
           |ORDER BY (id = ?) ASC, random() LIMIT 1""".stripMargin
      )
      q.setArray(1, c.createArrayOf("uuid", familyIds.toArray[AnyRef]))
      q.setObject(2, not.orNull)
      entries(c, q.executeQuery()).headOption
    }

  def find(id: UUID): Task[Option[Entry]] =
    withConnection("find") { c =>
      val q = c.prepareStatement(s"SELECT $Columns FROM entries WHERE id = ?")
      q.setObject(1, id)
      entries(c, q.executeQuery()).headOption
    }

  /** Saves the entry and its photos; the photo files are written before the rows that name them. */
  def add(familyId: UUID, childId: Option[UUID], text: String, authorEmail: String, authorName: String, at: Instant, photos: List[NewPhoto]): Task[UUID] =
    for
      entryId <- ZIO.succeed(UUID.randomUUID())
      saved   <- ZIO.foreach(photos)(p => writePhoto(p.bytes).map(id => Photo(id, entryId, p.contentType)))
      _       <- withConnection("add") { c =>
                   c.setAutoCommit(false)
                   try
                     val s = c.prepareStatement(
                       "INSERT INTO entries (id, family_id, child_id, text, author_email, author_name, created_at) VALUES (?, ?, ?, ?, ?, ?, ?)"
                     )
                     s.setObject(1, entryId); s.setObject(2, familyId); s.setObject(3, childId.orNull); s.setString(4, text)
                     s.setString(5, authorEmail); s.setString(6, authorName); s.setTimestamp(7, Timestamp.from(at))
                     s.executeUpdate()
                     saved.foreach { p =>
                       val ps = c.prepareStatement("INSERT INTO photos (id, entry_id, content_type) VALUES (?, ?, ?)")
                       ps.setObject(1, p.id); ps.setObject(2, p.entryId); ps.setString(3, p.contentType); ps.executeUpdate()
                     }
                     c.commit()
                   catch
                     case e: Throwable =>
                       c.rollback()
                       throw e
                 }
    yield entryId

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

  /** A photo's type, bytes, and the family whose entry it's on (only they may see it). */
  def photo(id: UUID): Task[Option[(String, Array[Byte], UUID)]] =
    withConnection("photo") { c =>
      val q = c.prepareStatement("SELECT p.content_type, e.family_id FROM photos p JOIN entries e ON e.id = p.entry_id WHERE p.id = ?")
      q.setObject(1, id)
      val rs = q.executeQuery()
      Option.when(rs.next())((rs.getString(1), rs.getObject(2, classOf[UUID])))
    }.flatMap {
      case None => ZIO.none
      case Some((contentType, family)) =>
        ZIO.attemptBlocking(Option.when(Files.exists(photoFile(id)))((contentType, Files.readAllBytes(photoFile(id)), family)))
    }

  private def photoFile(id: UUID): Path = photoDir.resolve(id.toString)

  private def writePhoto(bytes: Array[Byte]): Task[UUID] =
    ZIO.attemptBlocking {
      Files.createDirectories(photoDir)
      val id = UUID.randomUUID()
      Files.write(photoFile(id), bytes)
      id
    }
