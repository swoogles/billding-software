package com.billding.dance

import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import zio.*
import zio.http.*
import zio.json.*

import javax.sql.DataSource

/** Each piece's formations: signed-in people read them, the piece's leaders replace them. */
final class StagePlans(ds: DataSource):
  private val db = Sql(ds, "dance")

  def get(piece: String): Task[Option[StagePlan]] = db("stage-get") { c =>
    val q = c.prepareStatement("SELECT body::text FROM stage_plans WHERE piece = ?")
    q.setString(1, piece)
    val rs = q.executeQuery()
    Option.when(rs.next())(rs.getString(1))
  }.flatMap(ZIO.foreach(_)(json =>
    ZIO.fromEither(json.fromJson[StagePlan]).mapError(e => IllegalStateException(s"a stored stage plan doesn't read: $e"))))

  def put(piece: String, plan: StagePlan, by: String): Task[Unit] = db("stage-put") { c =>
    val q = c.prepareStatement(
      """INSERT INTO stage_plans (piece, body, updated_by) VALUES (?, ?::jsonb, ?)
        |ON CONFLICT (piece) DO UPDATE SET body = EXCLUDED.body, updated_by = EXCLUDED.updated_by, updated_at = now()""".stripMargin)
    q.setString(1, piece); q.setString(2, plan.toJson); q.setString(3, by)
    q.executeUpdate(): Unit
  }

  def remove(piece: String): Task[Unit] = db("stage-remove") { c =>
    val q = c.prepareStatement("DELETE FROM stage_plans WHERE piece = ?")
    q.setString(1, piece)
    q.executeUpdate(): Unit
  }

object StagePlans:
  val MaxBytes: Int = 1024 * 1024

  def routes(plans: StagePlans, leaders: Leaders): Routes[Any, Response] =
    def known(piece: String) =
      ZIO.fromOption(Butte.piece(piece)).orElse(refuse(Status.NotFound, s"There's no piece called $piece."))

    Routes(
      // The printable sheet for drawing formations by hand (tools/stage_sheet.py makes it).
      Method.GET / "stage-sheet.pdf" -> handler(
        com.billding.platform.pwa.WebApp.resource("dance", "stage-sheet.pdf", MediaType.application.pdf,
          Header.Custom("Content-Disposition", "inline; filename=\"stage-sheet.pdf\""))),
      Method.GET / "api" / "stage" / string("piece") -> handler((piece: String, r: Request) =>
        as("dance-stage", r, "Sign in to see the formations.") { _ =>
          for
            _     <- known(piece)
            plan  <- plans.get(piece)
            leads <- leaders.pieces(r)
          yield ok(StageSheet(piece, plan, leads(piece)))
        }
      ),
      // A leader uploads dance-formations' numbered file as it is.
      Method.PUT / "api" / "stage" / string("piece") -> handler((piece: String, r: Request) =>
        leaders.only("dance-stage-save", r, "the formations") { (me, leads) =>
          for
            _     <- known(piece)
            _     <- Leaders.need(leads, Some(piece), "formations")
            bytes <- r.body.asArray.orElse(refuse(Status.BadRequest, "That upload couldn't be read."))
            _     <- ZIO.when(bytes.length > MaxBytes)(refuse(Status.BadRequest, "That file is too big for a formations file."))
            plan  <- ZIO.fromEither(StagePlan.read(String(bytes, "UTF-8"))).catchAll(p => refuse(Status.BadRequest, p))
            _     <- plans.put(piece, plan, me)
          yield ok(StageSheet(piece, Some(plan), canEdit = true))
        }
      ),
      Method.DELETE / "api" / "stage" / string("piece") -> handler((piece: String, r: Request) =>
        leaders.only("dance-stage-remove", r, "the formations") { (_, leads) =>
          for
            _ <- known(piece)
            _ <- Leaders.need(leads, Some(piece), "formations")
            _ <- plans.remove(piece)
          yield ok(StageSheet(piece, None, canEdit = true))
        }
      ),
    )
