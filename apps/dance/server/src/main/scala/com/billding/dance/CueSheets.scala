package com.billding.dance

import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import zio.*
import zio.http.*
import zio.json.*

import javax.sql.DataSource

/** Each piece's rehearsal cues and song: everyone reads the cues, signed-in people fetch the song,
  * and the piece's leaders save both. A piece nobody has marked yet reads as its default sheet.
  */
final class CueSheets(ds: DataSource):
  private val db = Sql(ds, "dance")

  def get(piece: String): Task[CueSheet] = db("cues-get") { c =>
    val q = c.prepareStatement("SELECT body::text FROM cue_sheets WHERE piece = ?")
    q.setString(1, piece)
    val rs = q.executeQuery()
    Option.when(rs.next())(rs.getString(1))
  }.flatMap {
    case None       => ZIO.succeed(CueSheet.defaultFor(piece))
    case Some(json) => ZIO.fromEither(json.fromJson[CueSheet]).mapError(e => IllegalStateException(s"a stored cue sheet doesn't read: $e"))
  }

  def put(piece: String, sheet: CueSheet, by: String): Task[Unit] = db("cues-put") { c =>
    val q = c.prepareStatement(
      """INSERT INTO cue_sheets (piece, body, updated_by) VALUES (?, ?::jsonb, ?)
        |ON CONFLICT (piece) DO UPDATE SET body = EXCLUDED.body, updated_by = EXCLUDED.updated_by, updated_at = now()""".stripMargin)
    q.setString(1, piece); q.setString(2, sheet.toJson); q.setString(3, by)
    q.executeUpdate(): Unit
  }

object CueSheets:
  def routes(sheets: CueSheets, songs: Songs, leaders: Leaders): Routes[Any, Response] =
    def known(piece: String) =
      ZIO.fromOption(Butte.piece(piece)).orElse(refuse(Status.NotFound, s"There's no piece called $piece."))

    Routes(
      Method.GET / "api" / "music" / string("piece") -> handler((piece: String, r: Request) =>
        handle("dance-cues")(
          for
            _     <- known(piece)
            sheet <- sheets.get(piece)
            leads <- leaders.pieces(r)
            song  <- songs.info(piece)
          yield ok(MusicSheet(piece, sheet, leads(piece), song))
        )
      ),
      Method.PUT / "api" / "music" / string("piece") -> handler((piece: String, r: Request) =>
        leaders.only("dance-cues-save", r, "cues") { (me, leads) =>
          for
            _     <- known(piece)
            _     <- Leaders.need(leads, Some(piece), "cues")
            in    <- body[CueSheet](r, 64 * 1024)
            clean  = CueSheet.clean(in)
            _     <- CueSheet.problems(clean) match
                       case Nil => ZIO.unit
                       case ps  => refuse(Status.BadRequest, ps.take(3).mkString("; ").capitalize)
            _     <- sheets.put(piece, clean, me)
            song  <- songs.info(piece)
          yield ok(MusicSheet(piece, clean, canEdit = true, song))
        }
      ),
      // The song itself, only for people signed in: the app keeps it in its own storage.
      Method.GET / "api" / "music" / string("piece") / "song" -> handler((piece: String, r: Request) =>
        as("dance-song", r, "Sign in to play the music.") { _ =>
          known(piece) *> songs.get(piece).flatMap {
            case None => refuse(Status.NotFound, "No song for that piece yet.")
            case Some((contentType, version, bytes)) =>
              ZIO.succeed(Response(
                status = Status.Ok,
                headers = Headers(
                  Header.Custom("Content-Type", contentType),
                  Header.Custom("Cache-Control", "private, no-store"),
                  Header.Custom("X-Song-Version", version),
                ),
                body = Body.fromArray(bytes),
              ))
          }
        }
      ),
      // A leader uploads the piece's song: the raw file, its name in X-File-Name.
      Method.PUT / "api" / "music" / string("piece") / "song" -> handler((piece: String, r: Request) =>
        leaders.only("dance-song-upload", r, "the song") { (me, leads) =>
          val name = r.headers.get("X-File-Name").map(n => java.net.URLDecoder.decode(n, "UTF-8")).getOrElse("song.mp3").take(200)
          val contentType = r.headers.get("Content-Type").getOrElse("application/octet-stream").takeWhile(_ != ';').trim
          for
            _     <- known(piece)
            _     <- Leaders.need(leads, Some(piece), "song")
            bytes <- r.body.asArray.orElse(refuse(Status.BadRequest, "That upload couldn't be read."))
            _     <- SongInfo.problem(name, contentType, bytes.length).fold(ZIO.unit)(p => refuse(Status.BadRequest, p))
            kind   = if contentType.startsWith("audio/") then contentType else "audio/mpeg"
            info  <- songs.put(piece, name, kind, bytes, me)
          yield ok(info)
        }
      ),
    )
