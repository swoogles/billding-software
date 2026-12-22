package com.billding.dance

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import zio.*

import java.security.MessageDigest
import javax.sql.DataSource

/** Each piece's rehearsal song, in `piece_songs`. A leader uploads it; only people signed in to the
  * dance app can fetch it (CueSheets' routes). Not DRM: it keeps the song off the open internet and
  * out of people's file systems, which is all the group needs.
  */
final class Songs(ds: DataSource):
  private val db = Sql(ds, "dance")

  def info(piece: String): Task[Option[SongInfo]] = db.connect("songs-info") {
    sql"SELECT name, version, size FROM piece_songs WHERE piece = $piece".query[(String, String, Int)].run().headOption.map(SongInfo(_, _, _))
  }

  /** The content type, version and bytes. */
  def get(piece: String): Task[Option[(String, String, Array[Byte])]] = db.connect("songs-get") {
    sql"SELECT content_type, version, bytes FROM piece_songs WHERE piece = $piece".query[(String, String, Array[Byte])].run().headOption
  }

  def put(piece: String, name: String, contentType: String, bytes: Array[Byte], by: String): Task[SongInfo] =
    val version = Songs.version(bytes)
    val size    = bytes.length
    db.connect("songs-put") {
      sql"""INSERT INTO piece_songs (piece, name, content_type, version, size, bytes, uploaded_by)
            VALUES ($piece, $name, $contentType, $version, $size, $bytes, $by)
            ON CONFLICT (piece) DO UPDATE SET name = EXCLUDED.name, content_type = EXCLUDED.content_type,
              version = EXCLUDED.version, size = EXCLUDED.size, bytes = EXCLUDED.bytes,
              uploaded_by = EXCLUDED.uploaded_by, uploaded_at = now()""".update.run()
    }.as(SongInfo(name, version, size))

object Songs:
  def version(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).take(8).map(b => f"${b & 0xff}%02x").mkString
