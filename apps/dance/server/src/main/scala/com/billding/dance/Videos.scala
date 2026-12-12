package com.billding.dance

import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*

import java.util.UUID
import javax.sql.DataSource

/** The teaching videos, in `videos`: anyone can watch; admins and grant holders (the leaders,
  * granted on the admin page) add, edit and remove them.
  */
final class Videos(ds: DataSource):
  private val db = Sql(ds, "dance")

  def all: Task[List[Video]] = db("videos-all") { c =>
    val rs = c.createStatement().executeQuery(
      "SELECT id, piece, title, youtube, start_seconds, description FROM videos WHERE removed_at IS NULL ORDER BY created_at")
    Iterator.continually(rs).takeWhile(_.next()).map(r =>
      Video(r.getString(1), r.getString(2), r.getString(3), r.getString(4), r.getInt(5), r.getString(6))
    ).toList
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
  def canEdit(r: Request): Boolean = SignedInUser.isGranted(r) || SignedInUser.isAdmin(r)

  def routes(videos: Videos): Routes[Any, Response] =
    /** Signed in and allowed to edit: their email. */
    def editor(stage: String, r: Request)(f: String => Task[Response]) =
      as(stage, r, "Sign in to add videos.") { me =>
        if canEdit(r) then f(me) else refuse(Status.Forbidden, "Only the leaders and admins can change videos.")
      }

    def checked(id: String, form: VideoForm) =
      Video.from(id, form) match
        case Right(v)       => ZIO.succeed(v)
        case Left(problems) => refuse(Status.BadRequest, problems.mkString("; ").capitalize)

    Routes(
      Method.GET / "api" / "videos" -> handler((r: Request) =>
        handle("dance-videos")(videos.all.map(vs => ok(VideoList(vs, canEdit(r)))))
      ),
      Method.POST / "api" / "videos" -> handler((r: Request) => editor("dance-video-add", r) { me =>
        for
          form <- body[VideoForm](r, 16 * 1024)
          v    <- checked(UUID.randomUUID().toString, form)
          _    <- videos.add(v, me)
        yield ok(v)
      }),
      Method.PUT / "api" / "videos" / string("id") -> handler((id: String, r: Request) => editor("dance-video-edit", r) { _ =>
        for
          form    <- body[VideoForm](r, 16 * 1024)
          v       <- checked(id, form)
          changed <- videos.update(v)
          _       <- refuse(Status.NotFound, "That video is gone.").unless(changed)
        yield ok(v)
      }),
      Method.DELETE / "api" / "videos" / string("id") -> handler((id: String, r: Request) => editor("dance-video-remove", r) { _ =>
        videos.remove(id).map(_ => Response.status(Status.NoContent))
      }),
      // Undo, right after removing it.
      Method.POST / "api" / "videos" / string("id") / "restore" -> handler((id: String, r: Request) => editor("dance-video-restore", r) { _ =>
        videos.restore(id).flatMap(back => if back then ZIO.succeed(Response.status(Status.NoContent)) else refuse(Status.NotFound, "That video is gone."))
      }),
    )
