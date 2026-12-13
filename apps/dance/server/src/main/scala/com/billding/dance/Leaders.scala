package com.billding.dance

import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import com.billding.platform.hosting.{Emails, Refused, SignedInUser}
import zio.*
import zio.http.*

import java.util.concurrent.ConcurrentHashMap
import javax.sql.DataSource

/** Who posts what. Admins and grant holders (granted Move the Butte on the admin page) lead every
  * piece. Anyone else leads the pieces an admin made them leader of here, in the dance app, by
  * canonical email: the same person whether they sign in with Google or an emailed link.
  *
  * Also remembers who has signed in to the dance app (`dancers_seen`), so the admin can pick a
  * leader from a list instead of typing.
  */
final class Leaders(ds: DataSource):
  private val db = Sql(ds, "dance")

  def leadsOf(email: String): Task[Set[String]] = db("leaders-of") { c =>
    val q = c.prepareStatement("SELECT piece FROM piece_leaders WHERE email = ?")
    q.setString(1, Emails.canonical(email))
    val rs = q.executeQuery()
    Iterator.continually(rs).takeWhile(_.next()).map(_.getString(1)).toSet
  }

  def all: Task[List[PieceLeader]] = db("leaders-all") { c =>
    val rs = c.createStatement().executeQuery("SELECT piece, email FROM piece_leaders ORDER BY piece, added_at")
    Iterator.continually(rs).takeWhile(_.next()).map(r => PieceLeader(r.getString(1), r.getString(2))).toList
  }

  def add(l: PieceLeader, by: String): Task[Unit] = db("leaders-add") { c =>
    val q = c.prepareStatement("INSERT INTO piece_leaders (piece, email, added_by) VALUES (?, ?, ?) ON CONFLICT DO NOTHING")
    q.setString(1, l.piece); q.setString(2, l.email); q.setString(3, by)
    q.executeUpdate(): Unit
  }

  def remove(l: PieceLeader): Task[Boolean] = db("leaders-remove") { c =>
    val q = c.prepareStatement("DELETE FROM piece_leaders WHERE piece = ? AND email = ?")
    q.setString(1, l.piece); q.setString(2, l.email)
    q.executeUpdate() > 0
  }

  /** Everyone who has signed in here, or saved their picks before this was kept. */
  def people: Task[List[String]] = db("leaders-people") { c =>
    val rs = c.createStatement().executeQuery(
      "SELECT email FROM dancers_seen UNION SELECT email FROM people ORDER BY 1")
    Iterator.continually(rs).takeWhile(_.next()).map(r => Emails.canonical(r.getString(1))).toList.distinct
  }

  private val noted = ConcurrentHashMap.newKeySet[String]()

  /** Note a signed-in visit: once per person per server start is plenty. */
  def seen(email: String): UIO[Unit] =
    val who = Emails.canonical(email)
    if !noted.add(who) then ZIO.unit
    else db("leaders-seen") { c =>
      val q = c.prepareStatement(
        "INSERT INTO dancers_seen (email) VALUES (?) ON CONFLICT (email) DO UPDATE SET last_seen = now()")
      q.setString(1, who)
      q.executeUpdate(): Unit
    }.catchAll(_ => ZIO.succeed(noted.remove(who)).unit)

  /** The pieces this person may post for. */
  def pieces(r: Request): Task[Set[String]] =
    if Leaders.everything(r) then ZIO.succeed(PieceLeader.all)
    else SignedInUser.email(r).fold(ZIO.succeed(Set.empty[String]))(leadsOf)

  /** Signed in and leading at least one piece: runs `f` with their email and pieces. */
  def only(stage: String, r: Request, what: String)(f: (String, Set[String]) => Task[Response]): UIO[Response] =
    as(stage, r, s"Sign in to change $what.") { me =>
      pieces(r).flatMap(ps =>
        if ps.isEmpty then refuse(Status.Forbidden, s"Only the piece's leaders and admins can change $what.")
        else f(me, ps))
    }

object Leaders:
  /** Admins and grant holders lead every piece. */
  def everything(r: Request): Boolean = SignedInUser.isGranted(r) || SignedInUser.isAdmin(r)

  /** A 403 unless `piece` is one of `leads`: None (for everyone) needs every piece. */
  def need(leads: Set[String], piece: Option[String], what: String): IO[Refused, Unit] =
    val ok = piece.fold(leads == PieceLeader.all)(leads)
    refuse(Status.Forbidden, s"Only that piece's leaders and admins can change its $what.").unless(ok).unit

  /** The answer to a change that names something no longer there. */
  def gone(what: String)(found: Boolean): IO[Refused, Response] =
    if found then ZIO.succeed(Response.status(Status.NoContent)) else refuse(Status.NotFound, s"That $what is gone.")

  /** The admin's page for choosing leaders. Only admins (AUTH_ADMIN_EMAILS) can see or change it. */
  def routes(leaders: Leaders): Routes[Any, Response] =
    def admin(stage: String, r: Request)(f: String => Task[Response]) =
      as(stage, r, "Sign in to choose leaders.") { me =>
        if SignedInUser.isAdmin(r) then f(me) else refuse(Status.Forbidden, "Only admins can choose piece leaders.")
      }

    def checked(form: LeaderForm) =
      PieceLeader.problems(form) match
        case Nil => ZIO.succeed(PieceLeader(form.piece, Emails.canonical(form.email)))
        case ps  => refuse(Status.BadRequest, ps.mkString("; ").capitalize)

    def board = leaders.all.zipWith(leaders.people)(LeaderBoard(_, _)).map(ok(_))

    Routes(
      Method.GET / "api" / "leaders" -> handler((r: Request) => admin("dance-leaders", r)(_ => board)),
      Method.POST / "api" / "leaders" -> handler((r: Request) => admin("dance-leader-add", r) { me =>
        body[LeaderForm](r, 4 * 1024).flatMap(checked).flatMap(leaders.add(_, me)) *> board
      }),
      Method.POST / "api" / "leaders" / "remove" -> handler((r: Request) => admin("dance-leader-remove", r) { _ =>
        body[LeaderForm](r, 4 * 1024).flatMap(f => leaders.remove(PieceLeader(f.piece, Emails.canonical(f.email)))) *> board
      }),
    )
