package com.billding.dance

import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import zio.*
import zio.http.*

import java.util.UUID
import javax.sql.DataSource

/** The teaching videos, in `videos`: anyone can watch; each piece's leaders (Leaders) add, edit,
  * reorder and remove its videos. Titles and descriptions come from YouTube (YouTubeLookup).
  */
final class Videos(ds: DataSource):
  private val db = Sql(ds, "dance")

  def all(leads: Set[String]): Task[VideoList] = db("videos-all") { c =>
    val rs = c.createStatement().executeQuery(
      """SELECT id, piece, title, youtube, start_seconds, description, music_offset, created_at > now() - interval '7 days' AS recent
        |FROM videos WHERE removed_at IS NULL ORDER BY position, created_at""".stripMargin)
    val recent = Set.newBuilder[String]
    val videos = Iterator.continually(rs).takeWhile(_.next()).map { r =>
      val video = Videos.read(r)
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
      """INSERT INTO videos (id, piece, title, youtube, start_seconds, description, added_by, music_offset, position)
        |VALUES (?, ?, ?, ?, ?, ?, ?, ?, (SELECT COALESCE(MAX(position), 0) + 1 FROM videos))""".stripMargin)
    List(v.id, v.piece, v.title, v.youtube).zipWithIndex.foreach((s, i) => q.setString(i + 1, s))
    q.setInt(5, v.startSeconds); q.setString(6, v.description); q.setString(7, by)
    q.setObject(8, v.musicOffset.map(Double.box).orNull, java.sql.Types.DOUBLE)
    q.executeUpdate(): Unit
  }

  /** Whether there was such a video to change. */
  def update(v: Video): Task[Boolean] = db("videos-update") { c =>
    val q = c.prepareStatement(
      "UPDATE videos SET piece = ?, title = ?, youtube = ?, start_seconds = ?, description = ?, music_offset = ?, updated_at = now() WHERE id = ? AND removed_at IS NULL")
    q.setString(1, v.piece); q.setString(2, v.title); q.setString(3, v.youtube)
    q.setInt(4, v.startSeconds); q.setString(5, v.description)
    q.setObject(6, v.musicOffset.map(Double.box).orNull, java.sql.Types.DOUBLE); q.setString(7, v.id)
    q.executeUpdate() > 0
  }

  /** The video as stored, if it hasn't been removed. */
  def get(id: String): Task[Option[Video]] = db("videos-get") { c =>
    val q = c.prepareStatement(
      "SELECT id, piece, title, youtube, start_seconds, description, music_offset FROM videos WHERE id = ? AND removed_at IS NULL")
    q.setString(1, id)
    val rs = q.executeQuery()
    Option.when(rs.next())(Videos.read(rs))
  }

  /** The two trade places in the order; false unless both are there. Ties (equal positions) are
    * broken first, so a swap always moves them.
    */
  def swap(a: String, b: String): Task[Boolean] = db.tx("videos-swap") { c =>
    c.createStatement().executeUpdate(
        """UPDATE videos SET position = ordered.n
          |FROM (SELECT id, row_number() OVER (ORDER BY position, created_at) AS n FROM videos) AS ordered
          |WHERE videos.id = ordered.id AND videos.position <> ordered.n""".stripMargin)
    val q = c.prepareStatement(
      """UPDATE videos SET position = other.position
        |FROM videos AS other
        |WHERE (videos.id, other.id) IN ((?, ?), (?, ?))
        |  AND videos.removed_at IS NULL AND other.removed_at IS NULL""".stripMargin)
    q.setString(1, a); q.setString(2, b); q.setString(3, b); q.setString(4, a)
    q.executeUpdate() == 2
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
  private def read(r: java.sql.ResultSet): Video =
    val offset = Option(r.getObject(7)).map(_.asInstanceOf[Number].doubleValue)
    Video(r.getString(1), r.getString(2), r.getString(3), r.getString(4), r.getInt(5), r.getString(6), offset)

  def routes(videos: Videos, leaders: Leaders, youtube: YouTubeLookup = YouTubeLookup.Live): Routes[Any, Response] =
    def editor(stage: String, r: Request)(f: (String, Set[String]) => Task[Response]) = leaders.only(stage, r, "videos")(f)

    def checked(form: VideoForm) =
      Video.check(form) match
        case Right(link)    => ZIO.succeed(link)
        case Left(problems) => refuse(Status.BadRequest, problems.mkString("; ").capitalize)

    /** What YouTube says about it; `keep` stands in if YouTube can't be reached (an edit of the same video). */
    def lookUp(id: String, keep: Option[Video]) =
      youtube.details(id).catchAll { e =>
        keep match
          case Some(v) if v.youtube == id =>
            ZIO.logWarning(s"dance-video-lookup: ${e.getMessage}; keeping the saved title").as(Some(YouTubeDetails(v.title, v.description)))
          case _ =>
            ZIO.logWarning(s"dance-video-lookup: ${e.getMessage}") *>
              refuse(Status.BadGateway, "Couldn't reach YouTube to get the video's title. Try again in a moment.")
      }.someOrElseZIO(refuse(Status.BadRequest, "YouTube won't share that video. Make it public or unlisted, then try again."))

    def build(id: String, form: VideoForm, keep: Option[Video]) =
      for
        link    <- checked(form)
        details <- lookUp(link._1, keep)
        v       <- ZIO.fromEither(Video.from(id, form, details)).orElse(refuse(Status.BadRequest, "That video can't be added."))
      yield v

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
          _    <- checked(form)
          _    <- Leaders.need(leads, Some(form.piece), "videos")
          v    <- build(UUID.randomUUID().toString, form, None)
          _    <- videos.add(v, me)
        yield ok(v)
      }),
      Method.PUT / "api" / "videos" / string("id") -> handler((id: String, r: Request) => editor("dance-video-edit", r) { (_, leads) =>
        for
          form    <- body[VideoForm](r, 16 * 1024)
          _       <- checked(form)
          _       <- theirs(id, leads)
          _       <- Leaders.need(leads, Some(form.piece), "videos")
          saved   <- videos.get(id)
          v       <- build(id, form, saved)
          changed <- videos.update(v)
          _       <- refuse(Status.NotFound, "That video is gone.").unless(changed)
        yield ok(v)
      }),
      // Move it past a neighbour in the list: they must lead the one they move.
      Method.POST / "api" / "videos" / string("id") / "swap" / string("other") -> handler((id: String, other: String, r: Request) => editor("dance-video-move", r) { (_, leads) =>
        for
          _       <- theirs(id, leads)
          swapped <- videos.swap(id, other)
          _       <- refuse(Status.NotFound, "That video is gone.").unless(swapped)
        yield Response.status(Status.NoContent)
      }),
      Method.DELETE / "api" / "videos" / string("id") -> handler((id: String, r: Request) => editor("dance-video-remove", r) { (_, leads) =>
        theirs(id, leads) *> videos.remove(id).map(_ => Response.status(Status.NoContent))
      }),
      // Undo, right after removing it.
      Method.POST / "api" / "videos" / string("id") / "restore" -> handler((id: String, r: Request) => editor("dance-video-restore", r) { (_, leads) =>
        theirs(id, leads) *> videos.restore(id).flatMap(Leaders.gone("video"))
      }),
    )
