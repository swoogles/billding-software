package com.billding.dance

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

  def info(piece: String): Task[Option[SongInfo]] = db("songs-info") { c =>
    val q = c.prepareStatement("SELECT name, version, size FROM piece_songs WHERE piece = ?")
    q.setString(1, piece)
    val rs = q.executeQuery()
    Option.when(rs.next())(SongInfo(rs.getString(1), rs.getString(2), rs.getInt(3)))
  }

  /** The content type, version and bytes. */
  def get(piece: String): Task[Option[(String, String, Array[Byte])]] = db("songs-get") { c =>
    val q = c.prepareStatement("SELECT content_type, version, bytes FROM piece_songs WHERE piece = ?")
    q.setString(1, piece)
    val rs = q.executeQuery()
    Option.when(rs.next())((rs.getString(1), rs.getString(2), rs.getBytes(3)))
  }

  def put(piece: String, name: String, contentType: String, bytes: Array[Byte], by: String): Task[SongInfo] =
    val version = Songs.version(bytes)
    db("songs-put") { c =>
      val q = c.prepareStatement(
        """INSERT INTO piece_songs (piece, name, content_type, version, size, bytes, uploaded_by) VALUES (?, ?, ?, ?, ?, ?, ?)
          |ON CONFLICT (piece) DO UPDATE SET name = EXCLUDED.name, content_type = EXCLUDED.content_type,
          |  version = EXCLUDED.version, size = EXCLUDED.size, bytes = EXCLUDED.bytes,
          |  uploaded_by = EXCLUDED.uploaded_by, uploaded_at = now()""".stripMargin)
      q.setString(1, piece); q.setString(2, name); q.setString(3, contentType); q.setString(4, version)
      q.setInt(5, bytes.length); q.setBytes(6, bytes); q.setString(7, by)
      q.executeUpdate(): Unit
    }.as(SongInfo(name, version, bytes.length))

object Songs:
  def version(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).take(8).map(b => f"${b & 0xff}%02x").mkString
