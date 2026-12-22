package com.billding.dance

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import zio.*
import zio.http.*

import java.util.UUID
import javax.sql.DataSource

/** Leaders post to-dos for one piece. Older rows can still have a null piece.
  * Dancers tick them off in their own Prefs.
  */
final class Todos(ds: DataSource):
  private val db = Sql(ds, "dance")

  def all: Task[List[Todo]] = db.connect("todos-all") {
    sql"SELECT id, text, piece FROM todos WHERE removed_at IS NULL ORDER BY created_at".query[(String, String, Option[String])].run().toList
      .map(Todo(_, _, _))
  }

  def add(t: Todo, by: String): Task[Unit] = db.connect("todos-add") {
    sql"INSERT INTO todos (id, text, piece, added_by) VALUES (${t.id}, ${t.text}, ${t.piece}, $by)".update.run()
  }.unit

  /** Whether there is such a to-do (removed or not), and its piece. */
  def pieceOf(id: String): Task[Option[Option[String]]] = db.connect("todos-piece") {
    sql"SELECT piece FROM todos WHERE id = $id".query[Option[String]].run().headOption
  }

  def update(t: Todo): Task[Boolean] = db.connect("todos-update") {
    sql"UPDATE todos SET text = ${t.text}, piece = ${t.piece}, updated_at = now() WHERE id = ${t.id} AND removed_at IS NULL".update.run() > 0
  }

  /** Hidden, not gone: [[restore]] brings it back where it was. */
  def remove(id: String): Task[Boolean] = db.connect("todos-remove") {
    sql"UPDATE todos SET removed_at = now() WHERE id = $id AND removed_at IS NULL".update.run() > 0
  }

  def restore(id: String): Task[Boolean] = db.connect("todos-restore") {
    sql"UPDATE todos SET removed_at = NULL WHERE id = $id AND removed_at IS NOT NULL".update.run() > 0
  }

object Todos:
  def routes(todos: Todos, leaders: Leaders): Routes[Any, Response] =
    def editor(stage: String, r: Request)(f: (String, Set[String]) => Task[Response]) = leaders.only(stage, r, "to-dos")(f)

    def checked(id: String, form: TodoForm) =
      Todo.from(id, form) match
        case Right(t)       => ZIO.succeed(t)
        case Left(problems) => refuse(Status.BadRequest, problems.mkString("; ").capitalize)

    /** The to-do's piece must be one they lead (one for everyone takes every piece). */
    def theirs(id: String, leads: Set[String]) =
      todos.pieceOf(id).flatMap {
        case None        => refuse(Status.NotFound, "That to-do is gone.")
        case Some(piece) => Leaders.need(leads, piece, "to-dos")
      }

    Routes(
      Method.GET / "api" / "todos" -> handler((r: Request) =>
        handle("dance-todos")(leaders.pieces(r).zipWith(todos.all)((leads, ts) => ok(TodoList(ts, leads.nonEmpty, leads))))
      ),
      Method.POST / "api" / "todos" -> handler((r: Request) => editor("dance-todo-add", r) { (me, leads) =>
        for
          form <- body[TodoForm](r, 8 * 1024)
          t    <- checked(UUID.randomUUID().toString, form)
          _    <- Leaders.need(leads, t.piece, "to-dos")
          _    <- todos.add(t, me)
        yield ok(t)
      }),
      Method.PUT / "api" / "todos" / string("id") -> handler((id: String, r: Request) => editor("dance-todo-edit", r) { (_, leads) =>
        for
          form    <- body[TodoForm](r, 8 * 1024)
          t       <- checked(id, form)
          _       <- theirs(id, leads)
          _       <- Leaders.need(leads, t.piece, "to-dos")
          changed <- todos.update(t)
          _       <- refuse(Status.NotFound, "That to-do is gone.").unless(changed)
        yield ok(t)
      }),
      Method.DELETE / "api" / "todos" / string("id") -> handler((id: String, r: Request) => editor("dance-todo-remove", r) { (_, leads) =>
        theirs(id, leads) *> todos.remove(id).map(_ => Response.status(Status.NoContent))
      }),
      Method.POST / "api" / "todos" / string("id") / "restore" -> handler((id: String, r: Request) => editor("dance-todo-restore", r) { (_, leads) =>
        theirs(id, leads) *> todos.restore(id).flatMap(Leaders.gone("to-do"))
      }),
    )
