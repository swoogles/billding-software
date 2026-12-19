package com.billding.dance

import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*

import java.nio.file.{Files, Path}
import java.util.UUID
import javax.sql.DataSource

/** The teaching videos, in `videos`: rehearsal recordings each piece's leaders (Leaders) upload
  * straight to the bucket (ObjectStore). VideoJobs puts the clean song over each one; signed-in
  * dancers download the result once and keep it on their phone. Leaders also rename, reorder and
  * remove them.
  */
final class Videos(ds: DataSource):
  private val db = Sql(ds, "dance")

  private val Columns = "id, piece, title, file_key, size, song_offset, state, note"

  private def read(r: java.sql.ResultSet): Video =
    val offset = Option(r.getObject("song_offset")).map(_.asInstanceOf[Number].doubleValue)
    val version = Option(r.getString("file_key")).fold("")(k => Integer.toHexString(k.hashCode))
    Video(r.getString("id"), r.getString("piece"), r.getString("title"), version, r.getLong("size"), offset,
      processing = r.getString("state") == "processing", note = r.getString("note"))

  def all(leads: Set[String]): Task[VideoList] = db("videos-all") { c =>
    val rs = c.createStatement().executeQuery(
      s"""SELECT $Columns, created_at > now() - interval '7 days' AS recent
         |FROM videos WHERE removed_at IS NULL AND original_key IS NOT NULL ORDER BY position, created_at""".stripMargin)
    val recent = Set.newBuilder[String]
    val videos = Iterator.continually(rs).takeWhile(_.next()).map { r =>
      val video = read(r)
      if r.getBoolean("recent") then recent += video.id
      video
    }.toList
    VideoList(videos, leads.nonEmpty, recent.result(), leads)
  }

  def get(id: String): Task[Option[Video]] = db("videos-get") { c =>
    val q = c.prepareStatement(s"SELECT $Columns FROM videos WHERE id = ? AND removed_at IS NULL AND original_key IS NOT NULL")
    q.setString(1, id)
    val rs = q.executeQuery()
    Option.when(rs.next())(read(rs))
  }

  /** The keys of the video dancers download, and its poster, once it's made. */
  def files(id: String): Task[Option[(Option[String], Option[String])]] = db("videos-files") { c =>
    val q = c.prepareStatement("SELECT file_key, poster_key FROM videos WHERE id = ? AND removed_at IS NULL")
    q.setString(1, id)
    val rs = q.executeQuery()
    Option.when(rs.next())((Option(rs.getString(1)), Option(rs.getString(2))))
  }

  /** The piece a video (removed or not) is for. */
  def pieceOf(id: String): Task[Option[String]] = db("videos-piece") { c =>
    val q = c.prepareStatement("SELECT piece FROM videos WHERE id = ?")
    q.setString(1, id)
    val rs = q.executeQuery()
    Option.when(rs.next())(rs.getString(1))
  }

  /** A new upload, waiting for VideoJobs. */
  def add(id: String, piece: String, title: String, originalKey: String, by: String): Task[Unit] = db("videos-add") { c =>
    val q = c.prepareStatement(
      """INSERT INTO videos (id, piece, title, original_key, state, added_by, position)
        |VALUES (?, ?, ?, ?, 'processing', ?, (SELECT COALESCE(MAX(position), 0) + 1 FROM videos))""".stripMargin)
    List(id, piece, title, originalKey, by).zipWithIndex.foreach((s, i) => q.setString(i + 1, s))
    q.executeUpdate(): Unit
  }

  /** Waiting to be made: the id, piece and original's key. */
  def waiting: Task[List[(String, String, String)]] = db("videos-waiting") { c =>
    val rs = c.createStatement().executeQuery(
      "SELECT id, piece, original_key FROM videos WHERE state = 'processing' AND removed_at IS NULL AND original_key IS NOT NULL ORDER BY created_at")
    Iterator.continually(rs).takeWhile(_.next()).map(r => (r.getString(1), r.getString(2), r.getString(3))).toList
  }

  def made(id: String, fileKey: String, posterKey: String, size: Long, offset: Option[Double], note: String): Task[Unit] =
    db("videos-made") { c =>
      val q = c.prepareStatement(
        "UPDATE videos SET file_key = ?, poster_key = ?, size = ?, song_offset = ?, note = ?, matcher = ?, state = 'ready', updated_at = now() WHERE id = ?")
      q.setString(1, fileKey); q.setString(2, posterKey); q.setLong(3, size)
      q.setObject(4, offset.map(Double.box).orNull, java.sql.Types.DOUBLE); q.setString(5, note)
      q.setInt(6, AudioSync.Version); q.setString(7, id)
      q.executeUpdate(): Unit
    }

  /** Videos an older matcher couldn't line up go back in the queue, to be made again. */
  def retryUnmatched: Task[Int] = db("videos-retry") { c =>
    val q = c.prepareStatement(
      """UPDATE videos SET state = 'processing', updated_at = now()
        |WHERE state = 'ready' AND song_offset IS NULL AND matcher < ? AND removed_at IS NULL AND original_key IS NOT NULL
        |  AND piece IN (SELECT piece FROM piece_songs)""".stripMargin)
    q.setInt(1, AudioSync.Version)
    q.executeUpdate()
  }

  /** A video that was already made keeps its copy (a retry that failed); a new one is marked failed. */
  def failed(id: String, note: String): Task[Unit] = db("videos-failed") { c =>
    val q = c.prepareStatement(
      """UPDATE videos SET state = CASE WHEN file_key IS NULL THEN 'failed' ELSE 'ready' END,
        |  note = CASE WHEN file_key IS NULL THEN ? ELSE note END, updated_at = now() WHERE id = ?""".stripMargin)
    q.setString(1, note); q.setString(2, id)
    q.executeUpdate(): Unit
  }

  /** Whether there was such a video to change. */
  def update(id: String, edit: VideoEdit): Task[Boolean] = db("videos-update") { c =>
    val q = c.prepareStatement("UPDATE videos SET piece = ?, title = ?, updated_at = now() WHERE id = ? AND removed_at IS NULL")
    q.setString(1, edit.piece); q.setString(2, edit.title.trim); q.setString(3, id)
    q.executeUpdate() > 0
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

  /** Hidden, not gone: [[restore]] brings it back where it was. The files stay in the bucket. */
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

/** Makes each uploaded video, one at a time (a phone's 4K recording is a lot of work for the
  * server): fetches the original, mixes in the piece's song (SongMixer), and stores the result.
  * Anything left half done by a restart is picked up again at startup.
  */
final class VideoJobs(videos: Videos, songs: Songs, store: ObjectStore, mixer: SongMixer, lock: Semaphore):
  def start(id: String, piece: String, original: String): UIO[Unit] =
    lock.withPermit(make(id, piece, original)).forkDaemon.unit

  def resume: UIO[Unit] =
    (videos.retryUnmatched.flatMap(n => ZIO.logInfo(s"dance-video-retry: $n unmatched video(s) to try again").when(n > 0)) *>
      videos.waiting.flatMap(ZIO.foreachDiscard(_)(start)))
      .catchAll(e => ZIO.logWarning(s"dance-video-resume: ${e.getMessage}"))

  private def make(id: String, piece: String, original: String): UIO[Unit] =
    ZIO.acquireReleaseWith(ZIO.attemptBlocking(Files.createTempDirectory("dance-video")))(dir =>
      ZIO.attemptBlocking(Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))).orDie
    ) { dir =>
      val recording = dir.resolve("original")
      val video = dir.resolve("video.mp4")
      val poster = dir.resolve("poster.jpg")
      for
        _     <- store.download(original, recording)
        song  <- songs.get(piece).flatMap(ZIO.foreach(_) { (_, _, bytes) =>
                   val path = dir.resolve("song")
                   ZIO.attemptBlocking(Files.write(path, bytes))
                 })
        found <- mixer.make(recording, song, video, poster)
        stamp  = UUID.randomUUID().toString.take(8)
        fileKey   = store.key("videos", id, s"video-$stamp.mp4")
        posterKey = store.key("videos", id, s"poster-$stamp.jpg")
        _     <- store.upload(video, fileKey, "video/mp4")
        _     <- store.upload(poster, posterKey, "image/jpeg")
        size  <- ZIO.attemptBlocking(Files.size(video))
        note   = (song, found) match
                   case (None, _)    => "This piece has no song uploaded yet, so the video keeps its own sound."
                   case (_, None)    => "Couldn't hear the song in this recording, so it keeps its own sound."
                   case (_, Some(_)) => ""
        _     <- videos.made(id, fileKey, posterKey, size, found.map(_.offset), note)
        _     <- ZIO.logInfo(s"dance-video-made $id: ${size / 1000000} MB, song at ${found.map(_.offset)}")
      yield ()
    }.catchAll { e =>
      (ZIO.logError(s"dance-video-make failed for $id: ${e.getMessage}") @@ ZIOAspect.annotated("stage" -> "dance-video-make")) *>
        videos.failed(id, "Something went wrong making this video. Remove it and upload it again.").ignore
    }

object Videos:
  def routes(videos: Videos, leaders: Leaders, storage: Option[(ObjectStore, VideoJobs)]): Routes[Any, Response] =
    def editor(stage: String, r: Request)(f: (String, Set[String]) => Task[Response]) = leaders.only(stage, r, "videos")(f)

    def bucket = storage.fold(refuse(Status.ServiceUnavailable, "Video storage isn't set up here."))(ZIO.succeed(_))

    def checked(piece: String, title: String) =
      Video.problems(piece, title) match
        case Nil      => ZIO.unit
        case problems => refuse(Status.BadRequest, problems.mkString("; ").capitalize)

    /** The video's piece must be one they lead; a video that isn't there is a 404. */
    def theirs(id: String, leads: Set[String]) =
      videos.pieceOf(id).flatMap {
        case None        => refuse(Status.NotFound, "That video is gone.")
        case Some(piece) => Leaders.need(leads, Some(piece), "videos")
      }

    /** Only someone signed in gets a file: it keeps the recordings off the open internet. */
    def signedIn(r: Request) = refuse(Status.Unauthorized, "Sign in to watch the videos.").when(SignedInUser.email(r).isEmpty)

    def redirect(url: String) = Response(Status.Found, Headers(Header.Location(URL.decode(url).toOption.get)))

    def originalKey(store: ObjectStore, id: String) = store.key("videos", id, "original")

    Routes(
      Method.GET / "api" / "videos" -> handler((r: Request) =>
        handle("dance-videos")(leaders.pieces(r).flatMap(videos.all).map(vs => ok(vs)))
      ),
      // Step 1 of adding one: where the browser sends the recording itself.
      Method.POST / "api" / "videos" / "uploads" -> handler((r: Request) => editor("dance-video-upload", r) { (_, leads) =>
        for
          ask        <- body[UploadRequest](r, 1024)
          _          <- Leaders.need(leads, Some(ask.piece), "videos")
          (store, _) <- bucket
          _          <- refuse(Status.BadRequest, s"A video can be at most ${Video.megabytes(Video.MaxBytes)}.").when(ask.size > Video.MaxBytes)
          id          = UUID.randomUUID().toString
        yield ok(UploadTicket(id, store.presign("PUT", originalKey(store, id), 3600)))
      }),
      // Step 2: it's uploaded; make the video.
      Method.POST / "api" / "videos" -> handler((r: Request) => editor("dance-video-add", r) { (me, leads) =>
        for
          (store, jobs) <- bucket
          up            <- body[VideoUpload](r, 4 * 1024)
          _             <- checked(up.piece, up.title)
          _             <- Leaders.need(leads, Some(up.piece), "videos")
          _             <- refuse(Status.BadRequest, "That upload didn't look right.").unless(scala.util.Try(UUID.fromString(up.id)).isSuccess)
          key            = originalKey(store, up.id)
          size          <- store.size(key)
          _             <- refuse(Status.BadRequest, "The upload didn't arrive. Try again.").when(size.forall(_ == 0))
          _             <- videos.add(up.id, up.piece, up.title.trim, key, me)
          _             <- jobs.start(up.id, up.piece, key)
          v             <- videos.get(up.id).someOrFail(new Exception("the new video is missing"))
        yield ok(v)
      }),
      Method.PUT / "api" / "videos" / string("id") -> handler((id: String, r: Request) => editor("dance-video-edit", r) { (_, leads) =>
        for
          edit    <- body[VideoEdit](r, 4 * 1024)
          _       <- checked(edit.piece, edit.title)
          _       <- theirs(id, leads)
          _       <- Leaders.need(leads, Some(edit.piece), "videos")
          changed <- videos.update(id, edit)
          _       <- refuse(Status.NotFound, "That video is gone.").unless(changed)
          v       <- videos.get(id).someOrFail(new Exception("the edited video is missing"))
        yield ok(v)
      }),
      // The file, for a phone to download once and keep; then its poster.
      Method.GET / "api" / "videos" / string("id") / "file" -> handler((id: String, r: Request) => handle("dance-video-file") {
        for
          _          <- signedIn(r)
          (store, _) <- bucket
          files      <- videos.files(id)
          key        <- ZIO.fromOption(files.flatMap(_._1)).orElse(refuse(Status.NotFound, "That video isn't ready."))
        yield redirect(store.presign("GET", key, 3600))
      }),
      Method.GET / "api" / "videos" / string("id") / "poster" -> handler((id: String, r: Request) => handle("dance-video-poster") {
        for
          _          <- signedIn(r)
          (store, _) <- bucket
          files      <- videos.files(id)
          key        <- ZIO.fromOption(files.flatMap(_._2)).orElse(refuse(Status.NotFound, "No poster yet."))
        yield redirect(store.presign("GET", key, 3600)).addHeader(Header.CacheControl.MaxAge(3000))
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
