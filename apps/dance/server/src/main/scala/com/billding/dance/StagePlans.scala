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

  /** The leaders' per-section formations, if they've started any. */
  def blocking(piece: String): Task[Option[Blocking]] = db("blocking-get") { c =>
    val q = c.prepareStatement("SELECT body::text FROM stage_blocking WHERE piece = ?")
    q.setString(1, piece)
    val rs = q.executeQuery()
    Option.when(rs.next())(rs.getString(1))
  }.flatMap(ZIO.foreach(_)(json =>
    ZIO.fromEither(json.fromJson[Blocking]).mapError(e => IllegalStateException(s"stored formations don't read: $e"))))

  def putBlocking(piece: String, b: Blocking, by: String): Task[Unit] = db("blocking-put") { c =>
    val q = c.prepareStatement(
      """INSERT INTO stage_blocking (piece, body, updated_by) VALUES (?, ?::jsonb, ?)
        |ON CONFLICT (piece) DO UPDATE SET body = EXCLUDED.body, updated_by = EXCLUDED.updated_by, updated_at = now()""".stripMargin)
    q.setString(1, piece); q.setString(2, b.toJson); q.setString(3, by)
    q.executeUpdate(): Unit
  }

  /** One section, leaving the others alone, so leaders editing different sections don't clash.
    * None empties it.
    */
  def putSection(piece: String, cue: String, s: Option[SectionSpots], by: String): Task[Unit] = db("blocking-section") { c =>
    val q = s match
      case Some(spots) =>
        val q = c.prepareStatement(
          "UPDATE stage_blocking SET body = jsonb_set(body, ARRAY['sections', ?]::text[], ?::jsonb, true), updated_by = ?, updated_at = now() WHERE piece = ?")
        q.setString(1, cue); q.setString(2, spots.toJson); q.setString(3, by); q.setString(4, piece); q
      case None =>
        val q = c.prepareStatement(
          "UPDATE stage_blocking SET body = body #- ARRAY['sections', ?]::text[], updated_by = ?, updated_at = now() WHERE piece = ?")
        q.setString(1, cue); q.setString(2, by); q.setString(3, piece); q
    q.executeUpdate(): Unit
  }

  /** The dancers' names, leaving the formations alone. */
  def putNames(piece: String, names: Map[String, String], by: String): Task[Unit] = db("blocking-names") { c =>
    val q = c.prepareStatement(
      "UPDATE stage_blocking SET body = jsonb_set(body, ARRAY['names']::text[], ?::jsonb, true), updated_by = ?, updated_at = now() WHERE piece = ?")
    q.setString(1, names.toJson); q.setString(2, by); q.setString(3, piece)
    q.executeUpdate(): Unit
  }

object StagePlans:
  val MaxBytes: Int = 1024 * 1024

  def routes(plans: StagePlans, cues: CueSheets, leaders: Leaders): Routes[Any, Response] =
    def known(piece: String) =
      ZIO.fromOption(Butte.piece(piece)).orElse(refuse(Status.NotFound, s"There's no piece called $piece."))

    // What the page gets: the leaders' sections played in song order when there are any, else the upload.
    def sheet(piece: String, canEdit: Boolean) =
      for
        uploaded <- plans.get(piece)
        blocking <- plans.blocking(piece)
        cueSheet <- cues.get(piece)
      yield StageSheet(piece, blocking.flatMap(_.plan(cueSheet)).orElse(uploaded), canEdit, blocking)

    def editing(stage: String, r: Request, piece: String)(f: String => ZIO[Any, Throwable, Unit]) =
      leaders.only(stage, r, "the formations") { (me, leads) =>
        for
          _     <- known(piece)
          _     <- Leaders.need(leads, Some(piece), "formations")
          _     <- f(me)
          s     <- sheet(piece, canEdit = true)
        yield ok(s)
      }

    def section(piece: String, cue: String) =
      for
        b <- plans.blocking(piece).someOrElseZIO(refuse(Status.Conflict, "Start this piece's formations first."))
        _ <- ZIO.when(cue.isEmpty || cue.length > 64)(refuse(Status.NotFound, "There's no such section."))
      yield b

    Routes(
      // The printable sheet for drawing formations by hand (tools/stage_sheet.py makes it).
      Method.GET / "stage-sheet.pdf" -> handler(
        com.billding.platform.pwa.WebApp.resource("dance", "stage-sheet.pdf", MediaType.application.pdf,
          Header.Custom("Content-Disposition", "inline; filename=\"stage-sheet.pdf\""))),
      Method.GET / "api" / "stage" / string("piece") -> handler((piece: String, r: Request) =>
        as("dance-stage", r, "Sign in to see the formations.") { _ =>
          for
            _     <- known(piece)
            leads <- leaders.pieces(r)
            s     <- sheet(piece, leads(piece))
          yield ok(s)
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
            s     <- sheet(piece, canEdit = true)
          yield ok(s)
        }
      ),
      // The leaders start a piece's formations (a roster, or every section from the upload).
      Method.PUT / "api" / "stage" / string("piece") / "blocking" -> handler((piece: String, r: Request) =>
        editing("dance-blocking-start", r, piece) { me =>
          for
            b <- body[Blocking](r, MaxBytes)
            _ <- Blocking.problems(b) match
                   case Nil => ZIO.unit
                   case ps  => refuse(Status.BadRequest, s"Those formations can't be saved: ${ps.mkString("; ")}.")
            _ <- plans.putBlocking(piece, b, me)
          yield ()
        }
      ),
      Method.PUT / "api" / "stage" / string("piece") / "sections" / string("cue") -> handler((piece: String, cue: String, r: Request) =>
        editing("dance-blocking-section", r, piece) { me =>
          for
            b <- section(piece, cue)
            s <- body[SectionSpots](r, MaxBytes)
            _ <- Blocking.sectionProblems(b, s) match
                   case Nil => ZIO.unit
                   case ps  => refuse(Status.BadRequest, s"That formation can't be saved: ${ps.mkString("; ")}.")
            _ <- plans.putSection(piece, cue, Some(s), me)
          yield ()
        }
      ),
      // The dancers' names, all at once: a blank name takes it away.
      Method.PUT / "api" / "stage" / string("piece") / "names" -> handler((piece: String, r: Request) =>
        editing("dance-blocking-names", r, piece) { me =>
          for
            b     <- plans.blocking(piece).someOrElseZIO(refuse(Status.Conflict, "Start this piece's formations first."))
            names <- body[Map[String, String]](r, MaxBytes)
            _     <- Blocking.nameProblems(b, names) match
                       case Nil => ZIO.unit
                       case ps  => refuse(Status.BadRequest, s"Those names can't be saved: ${ps.mkString("; ")}.")
            _     <- plans.putNames(piece, Blocking.tidyNames(b, names), me)
          yield ()
        }
      ),
      Method.DELETE / "api" / "stage" / string("piece") / "sections" / string("cue") -> handler((piece: String, cue: String, r: Request) =>
        editing("dance-blocking-clear", r, piece) { me =>
          section(piece, cue).flatMap(_ => plans.putSection(piece, cue, None, me))
        }
      ),
      Method.DELETE / "api" / "stage" / string("piece") -> handler((piece: String, r: Request) =>
        leaders.only("dance-stage-remove", r, "the formations") { (_, leads) =>
          for
            _ <- known(piece)
            _ <- Leaders.need(leads, Some(piece), "formations")
            _ <- plans.remove(piece)
            s <- sheet(piece, canEdit = true)
          yield ok(s)
        }
      ),
    )
