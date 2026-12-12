package com.billding.dance

import com.billding.platform.db.Sql
import com.billding.platform.hosting.Requests.*
import zio.*
import zio.http.*

import java.util.UUID
import javax.sql.DataSource

/** The leaders' to-dos, in `todos`, for one piece or everyone: anyone can see them (and tick them
  * off in their own Prefs); leaders add, edit and remove them.
  */
final class Todos(ds: DataSource):
  private val db = Sql(ds, "dance")

  def all: Task[List[Todo]] = db("todos-all") { c =>
    val rs = c.createStatement().executeQuery("SELECT id, text, piece FROM todos WHERE removed_at IS NULL ORDER BY created_at")
    Iterator.continually(rs).takeWhile(_.next()).map(r => Todo(r.getString(1), r.getString(2), Option(r.getString(3)))).toList
  }

  def add(t: Todo, by: String): Task[Unit] = db("todos-add") { c =>
    val q = c.prepareStatement("INSERT INTO todos (id, text, piece, added_by) VALUES (?, ?, ?, ?)")
    q.setString(1, t.id); q.setString(2, t.text); q.setString(3, t.piece.orNull); q.setString(4, by)
    q.executeUpdate(): Unit
  }

  def update(t: Todo): Task[Boolean] = db("todos-update") { c =>
    val q = c.prepareStatement("UPDATE todos SET text = ?, piece = ?, updated_at = now() WHERE id = ? AND removed_at IS NULL")
    q.setString(1, t.text); q.setString(2, t.piece.orNull); q.setString(3, t.id)
    q.executeUpdate() > 0
  }

  private def mark(stage: String, sql: String)(id: String): Task[Boolean] = db(stage) { c =>
    val q = c.prepareStatement(sql)
    q.setString(1, id)
    q.executeUpdate() > 0
  }

  /** Hidden, not gone: [[restore]] brings it back where it was. */
  val remove: String => Task[Boolean]  = mark("todos-remove", "UPDATE todos SET removed_at = now() WHERE id = ? AND removed_at IS NULL")
  val restore: String => Task[Boolean] = mark("todos-restore", "UPDATE todos SET removed_at = NULL WHERE id = ? AND removed_at IS NOT NULL")

object Todos:
  def routes(todos: Todos): Routes[Any, Response] =
    def editor(stage: String, r: Request)(f: String => Task[Response]) = Leaders.only(stage, r, "to-dos")(f)

    def checked(id: String, form: TodoForm) =
      Todo.from(id, form) match
        case Right(t)       => ZIO.succeed(t)
        case Left(problems) => refuse(Status.BadRequest, problems.mkString("; ").capitalize)

    Routes(
      Method.GET / "api" / "todos" -> handler((r: Request) =>
        handle("dance-todos")(todos.all.map(ts => ok(TodoList(ts, Leaders.canEdit(r)))))
      ),
      Method.POST / "api" / "todos" -> handler((r: Request) => editor("dance-todo-add", r) { me =>
        for
          form <- body[TodoForm](r, 8 * 1024)
          t    <- checked(UUID.randomUUID().toString, form)
          _    <- todos.add(t, me)
        yield ok(t)
      }),
      Method.PUT / "api" / "todos" / string("id") -> handler((id: String, r: Request) => editor("dance-todo-edit", r) { _ =>
        for
          form    <- body[TodoForm](r, 8 * 1024)
          t       <- checked(id, form)
          changed <- todos.update(t)
          _       <- refuse(Status.NotFound, "That to-do is gone.").unless(changed)
        yield ok(t)
      }),
      Method.DELETE / "api" / "todos" / string("id") -> handler((id: String, r: Request) => editor("dance-todo-remove", r) { _ =>
        todos.remove(id).map(_ => Response.status(Status.NoContent))
      }),
      Method.POST / "api" / "todos" / string("id") / "restore" -> handler((id: String, r: Request) => editor("dance-todo-restore", r) { _ =>
        todos.restore(id).flatMap(Leaders.gone("to-do"))
      }),
    )
