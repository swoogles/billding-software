package com.billding.dance

import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import zio.*
import zio.http.*
import zio.json.*

import javax.sql.DataSource

/** Each piece's rehearsal cues: everyone reads them, the piece's leaders save them. A piece nobody has
  * marked yet reads as its default sheet.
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
  def routes(sheets: CueSheets, leaders: Leaders): Routes[Any, Response] =
    def known(piece: String) =
      ZIO.fromOption(Butte.piece(piece)).orElse(refuse(Status.NotFound, s"There's no piece called $piece."))

    Routes(
      Method.GET / "api" / "music" / string("piece") -> handler((piece: String, r: Request) =>
        handle("dance-cues")(known(piece) *> sheets.get(piece).zipWith(leaders.pieces(r))((s, leads) => ok(MusicSheet(piece, s, leads(piece)))))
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
          yield ok(MusicSheet(piece, clean, canEdit = true))
        }
      ),
    )
