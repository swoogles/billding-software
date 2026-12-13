package com.billding.dance

import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import zio.*
import zio.http.*

import java.util.UUID
import javax.sql.DataSource

/** The teaching videos, in `videos`: anyone can watch; each piece's leaders (Leaders) add, edit
  * and remove its videos.
  */
final class Videos(ds: DataSource):
  private val db = Sql(ds, "dance")

  def all(leads: Set[String]): Task[VideoList] = db("videos-all") { c =>
    val rs = c.createStatement().executeQuery(
      """SELECT id, piece, title, youtube, start_seconds, description, created_at > now() - interval '7 days' AS recent
        |FROM videos WHERE removed_at IS NULL ORDER BY created_at""".stripMargin)
    val recent = Set.newBuilder[String]
    val videos = Iterator.continually(rs).takeWhile(_.next()).map { r =>
      val video = Video(r.getString(1), r.getString(2), r.getString(3), r.getString(4), r.getInt(5), r.getString(6))
      if r.getBoolean("recent") then recent += video.id
      video
    }.toList
    VideoList(videos, leads.nonEmpty, recent.result(), leads)
  }

  /** The piece a video (removed or not) is for. */
  def pieceOf(id: String): Task[Option[String]] = db("videos-piece") { c =>
    val q = c.prepareStatement("SELECT piece FROM videos WHERE id = ?")
    q.setString(1, id)
    val rs = q.executeQuery()
    Option.when(rs.next())(rs.getString(1))
  }

  def add(v: Video, by: String): Task[Unit] = db("videos-add") { c =>
    val q = c.prepareStatement(
      "INSERT INTO videos (id, piece, title, youtube, start_seconds, description, added_by) VALUES (?, ?, ?, ?, ?, ?, ?)")
    List(v.id, v.piece, v.title, v.youtube).zipWithIndex.foreach((s, i) => q.setString(i + 1, s))
    q.setInt(5, v.startSeconds); q.setString(6, v.description); q.setString(7, by)
    q.executeUpdate(): Unit
  }

  /** Whether there was such a video to change. */
  def update(v: Video): Task[Boolean] = db("videos-update") { c =>
    val q = c.prepareStatement(
      "UPDATE videos SET piece = ?, title = ?, youtube = ?, start_seconds = ?, description = ?, updated_at = now() WHERE id = ? AND removed_at IS NULL")
    q.setString(1, v.piece); q.setString(2, v.title); q.setString(3, v.youtube)
    q.setInt(4, v.startSeconds); q.setString(5, v.description); q.setString(6, v.id)
    q.executeUpdate() > 0
  }

  /** Hidden, not gone: [[restore]] brings it back where it was. */
  def remove(id: String): Task[Boolean] = db("videos-remove") { c =>
    val q = c.prepareStatement("UPDATE videos SET removed_at = now() WHERE id = ? AND removed_at IS NULL")
    q.setString(1, id)
    q.executeUpdate() > 0
  }

  def restore(id: String): Task[Boolean] = db("videos-restore") { c =>
    val q = c.prepareStatement("UPDATE videos SET removed_at = NULL WHERE id = ? AND removed_at IS NOT NULL")
    q.setString(1, id)
    q.executeUpdate() > 0
  }

object Videos:
  def routes(videos: Videos, leaders: Leaders): Routes[Any, Response] =
    def editor(stage: String, r: Request)(f: (String, Set[String]) => Task[Response]) = leaders.only(stage, r, "videos")(f)

    def checked(id: String, form: VideoForm) =
      Video.from(id, form) match
        case Right(v)       => ZIO.succeed(v)
        case Left(problems) => refuse(Status.BadRequest, problems.mkString("; ").capitalize)

    /** The video's piece must be one they lead; a video that isn't there is a 404. */
    def theirs(id: String, leads: Set[String]) =
      videos.pieceOf(id).flatMap {
        case None        => refuse(Status.NotFound, "That video is gone.")
        case Some(piece) => Leaders.need(leads, Some(piece), "videos")
      }

    Routes(
      Method.GET / "api" / "videos" -> handler((r: Request) =>
        handle("dance-videos")(leaders.pieces(r).flatMap(videos.all).map(vs => ok(vs)))
      ),
      Method.POST / "api" / "videos" -> handler((r: Request) => editor("dance-video-add", r) { (me, leads) =>
        for
          form <- body[VideoForm](r, 16 * 1024)
          v    <- checked(UUID.randomUUID().toString, form)
          _    <- Leaders.need(leads, Some(v.piece), "videos")
          _    <- videos.add(v, me)
        yield ok(v)
      }),
      Method.PUT / "api" / "videos" / string("id") -> handler((id: String, r: Request) => editor("dance-video-edit", r) { (_, leads) =>
        for
          form    <- body[VideoForm](r, 16 * 1024)
          v       <- checked(id, form)
          _       <- theirs(id, leads)
          _       <- Leaders.need(leads, Some(v.piece), "videos")
          changed <- videos.update(v)
          _       <- refuse(Status.NotFound, "That video is gone.").unless(changed)
        yield ok(v)
      }),
      Method.DELETE / "api" / "videos" / string("id") -> handler((id: String, r: Request) => editor("dance-video-remove", r) { (_, leads) =>
        theirs(id, leads) *> videos.remove(id).map(_ => Response.status(Status.NoContent))
      }),
      // Undo, right after removing it.
      Method.POST / "api" / "videos" / string("id") / "restore" -> handler((id: String, r: Request) => editor("dance-video-restore", r) { (_, leads) =>
        theirs(id, leads) *> videos.restore(id).flatMap(Leaders.gone("video"))
      }),
    )
