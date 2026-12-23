package com.billding.sayings

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.db.Pg.given
import com.billding.platform.hosting.FileStore
import zio.*

import java.time.Instant
import java.util.UUID
import javax.sql.DataSource

final case class Photo(id: UUID, entryId: UUID, contentType: String) derives DbCodec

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

/** Entries in the `sayings` schema, each in one family; photo files in `files` as photos/<id>. */
final class SayingsStore(ds: DataSource, files: FileStore):
  import SayingsStore.*

  private val db = Sql(ds, "sayings")

  /** The entries with their photos. */
  private def withPhotos(rows: Vector[Row])(using DbCon): List[Entry] =
    val list = rows.toList.map(_.entry)
    if list.isEmpty then list
    else
      val ids     = list.map(_.id)
      val byEntry = sql"SELECT id, entry_id, content_type FROM photos WHERE entry_id = ANY ($ids) ORDER BY created_at, id"
        .query[Photo].run().toList.groupBy(_.entryId)
      list.map(e => e.copy(photos = byEntry.getOrElse(e.id, Nil)))

  /** A family's entries, newest first. */
  def all(familyId: UUID): Task[List[Entry]] =
    db.connect("list")(withPhotos(sql"SELECT $Columns FROM entries WHERE family_id = $familyId ORDER BY created_at DESC, id".query[Row].run()))

  def count(familyId: UUID): Task[Int] =
    db.connect("count")(sql"SELECT count(*) FROM entries WHERE family_id = $familyId".query[Long].run().head.toInt)

  /** One entry at random from these families, other than `not` when there's another. */
  def random(familyIds: List[UUID], not: Option[UUID]): Task[Option[Entry]] =
    db.connect("random") {
      withPhotos(
        sql"""SELECT $Columns FROM entries WHERE family_id = ANY ($familyIds)
              ORDER BY (id = $not) ASC, random() LIMIT 1""".query[Row].run()
      ).headOption
    }

  def find(id: UUID): Task[Option[Entry]] =
    db.connect("find")(withPhotos(sql"SELECT $Columns FROM entries WHERE id = $id".query[Row].run()).headOption)

  /** Saves the entry and its photos; the photo files are written before the rows that name them. */
  def add(familyId: UUID, childId: Option[UUID], text: String, authorEmail: String, authorName: String, at: Instant, photos: List[NewPhoto]): Task[UUID] =
    for
      entryId <- ZIO.succeed(UUID.randomUUID())
      saved   <- ZIO.foreach(photos)(p => writePhoto(p).map(id => Photo(id, entryId, p.contentType)))
      _       <- db.transact("add") {
                   sql"""INSERT INTO entries (id, family_id, child_id, text, author_email, author_name, created_at)
                         VALUES ($entryId, $familyId, $childId, $text, $authorEmail, $authorName, $at)""".update.run()
                   saved.foreach(insertPhoto)
                 }
    yield entryId

  private def insertPhoto(p: Photo)(using DbCon): Unit =
    sql"INSERT INTO photos (id, entry_id, content_type) VALUES (${p.id}, ${p.entryId}, ${p.contentType})".update.run(): Unit

  /** Adds photos to an existing entry. */
  def addPhotos(entryId: UUID, photos: List[NewPhoto]): Task[Unit] =
    ZIO.foreachDiscard(photos)(p => writePhoto(p).flatMap(id => db.connect("add-photo")(insertPhoto(Photo(id, entryId, p.contentType)))))

  def delete(id: UUID): Task[Unit] =
    for
      photoIds <- db.connect("delete") {
                    val ids = sql"SELECT id FROM photos WHERE entry_id = $id".query[UUID].run().toList
                    sql"DELETE FROM entries WHERE id = $id".update.run()
                    ids
                  }
      _        <- ZIO.foreachDiscard(photoIds)(p => files.delete(photoKey(p)))
    yield ()

  /** A photo's type, bytes, and the family whose entry it's on (only they may see it). */
  def photo(id: UUID): Task[Option[(String, Array[Byte], UUID)]] =
    db.connect("photo") {
      sql"SELECT p.content_type, e.family_id FROM photos p JOIN entries e ON e.id = p.entry_id WHERE p.id = $id".query[(String, UUID)].run().headOption
    }.flatMap {
      case None => ZIO.none
      case Some((contentType, family)) =>
        files.get(photoKey(id)).map(_.map((contentType, _, family)))
    }

  private def writePhoto(p: NewPhoto): Task[UUID] =
    val id = UUID.randomUUID()
    files.put(photoKey(id), p.bytes, p.contentType).as(id)

  /** Every photo's key and type. */
  def photoFiles: Task[List[(String, String)]] =
    db.connect("photo-files")(sql"SELECT id, content_type FROM photos".query[(UUID, String)].run().toList.map((id, t) => photoKey(id) -> t))

object SayingsStore:
  /** The Blood version of Sayings finds them by the same key, after the bucket's prefix. */
  private def photoKey(id: UUID) = s"photos/$id"

  private val Columns = SqlLiteral("id, family_id, child_id, text, author_email, author_name, created_at")

  /** An `entries` row, in [[Columns]] order. */
  private final case class Row(
    id: UUID, familyId: UUID, childId: Option[UUID], text: String, authorEmail: String, authorName: String, createdAt: Instant,
  ) derives DbCodec:
    def entry: Entry = Entry(id, familyId, childId, text, authorEmail, authorName, createdAt, Nil)
