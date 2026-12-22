package com.billding.lines

import com.billding.platform.db.{Sql, database}
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp, Requests, SignedInUser}
import com.billding.platform.hosting.Requests.{body, ok, pathId, refuse, valid}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*
import zio.json.*

import java.sql.Connection
import java.util.UUID
import javax.sql.DataSource

/** Learn your lines, at lines.<domain>: the revival of memorizemylines.com. The public-domain
  * plays are open to anyone, no sign-in; adding your own script takes signing in, and it stays
  * yours alone. Practice views, sections and reading cues aloud all happen in the browser.
  */
object LinesApp extends HostedApp:
  val name      = "lines"
  val subdomain = "lines"
  override val title       = "Learn your lines"
  override val description = "Memorize a part: first letters, blank lines with cues, cues read aloud"
  val access    = Access.SignedIn
  override val agentReads = List(
    AppRead.data("list_plays", "Built-in plays and their IDs.") {
      import zio.json.*
      Plays.all.toJson
    },
    AppRead.get("my_scripts", "List my personal scripts and IDs.", "/api/mine"),
    AppRead.byId("get_script", "One of my scripts by id from my_scripts.")(id => s"/api/mine/$id"),
  )

  val Schema = "lines"

  val web = WebApp(
    folder          = "lines",
    name            = "Learn your lines",
    shortName       = "Lines",
    description     = "Memorize a part: first letters, blank lines with cues, cues read aloud.",
    themeColor      = "#3b3366",
    backgroundColor = "#f7f5f0",
    // The plays come along, so any of them opens with no signal.
    shell           = List("/client.js", "/app.css") ++ Plays.all.map(p => Plays.path(p.id)),
  )

  /** Everything but someone's own scripts: open to anyone, signed in or not. */
  override val publicPaths: Set[String] =
    Set("/", "/client.js", "/app.css", "/icon.svg", "/sw.js", WebApp.ManifestPath, WebApp.PlatformCssPath, WebApp.LauncherIconPath) ++
      Set("icon-192", "icon-512", "maskable-512", "apple-touch-180").map(i => s"/icons/$i.png") ++
      Plays.all.map(p => Plays.path(p.id))

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      pool <- context.database(Schema)
    yield Api(ScriptStore(pool)).routes

/** Scripts people added, each visible to its owner alone. */
final class ScriptStore(ds: DataSource):
  private val db = Sql(ds, "lines")

  def list(owner: String): Task[List[MyScriptInfo]] =
    db("list") { c =>
      val q = c.prepareStatement("SELECT id, title, updated_at FROM scripts WHERE owner = ? ORDER BY updated_at DESC")
      q.setString(1, owner)
      val rs  = q.executeQuery()
      val out = List.newBuilder[MyScriptInfo]
      while rs.next() do out += MyScriptInfo(rs.getObject(1, classOf[UUID]).toString, rs.getString(2), rs.getTimestamp(3).toInstant.toString)
      out.result()
    }

  def get(owner: String, id: UUID): Task[Option[MyScript]] =
    db("get") { c =>
      val q = c.prepareStatement("SELECT title, body, updated_at FROM scripts WHERE id = ? AND owner = ?")
      q.setObject(1, id); q.setString(2, owner)
      val rs = q.executeQuery()
      Option.when(rs.next())(MyScript(id.toString, rs.getString(1), rs.getString(2), rs.getTimestamp(3).toInstant.toString))
    }

  def create(owner: String, title: String, body: String): Task[UUID] =
    db("create") { c =>
      val id = UUID.randomUUID()
      val in = c.prepareStatement("INSERT INTO scripts (id, owner, title, body) VALUES (?, ?, ?, ?)")
      in.setObject(1, id); in.setString(2, owner); in.setString(3, title); in.setString(4, body)
      in.executeUpdate()
      id
    }

  /** False if it isn't theirs (or doesn't exist). */
  def update(owner: String, id: UUID, title: String, body: String): Task[Boolean] =
    db("update") { c =>
      val up = c.prepareStatement("UPDATE scripts SET title = ?, body = ?, updated_at = now() WHERE id = ? AND owner = ?")
      up.setString(1, title); up.setString(2, body); up.setObject(3, id); up.setString(4, owner)
      up.executeUpdate() == 1
    }

  def delete(owner: String, id: UUID): Task[Boolean] =
    db("delete") { c =>
      val d = c.prepareStatement("DELETE FROM scripts WHERE id = ? AND owner = ?")
      d.setObject(1, id); d.setString(2, owner)
      d.executeUpdate() == 1
    }

final class Api(store: ScriptStore):
  import LinesApp.web

  private def as(stage: String, request: Request)(f: String => Task[Response]): UIO[Response] =
    Requests.as(stage, request, signIn = "Sign in to keep your own scripts.")(f)

  private val notYours = "That isn't one of yours."

  private def script(request: Request): IO[Throwable, SaveScript.Checked] =
    body[SaveScript](request).flatMap(s => valid(s.parse))

  private def saved(id: UUID, s: SaveScript.Checked) = ok(Saved(id.toString, s.title, s.characters))

  private def play(file: String): Response =
    Plays.all.find(p => s"${p.id}.txt" == file).fold(Response.status(Status.NotFound))(p =>
      web.resource(s"plays/${p.id}.txt", MediaType.text.plain)
    )

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""                  -> handler(web.page),
    Method.GET / "plays" / string("file") -> handler((f: String, _: Request) => play(f)),
    Method.GET / "api" / "mine"      -> handler((r: Request) => as("lines-list", r)(e => store.list(e).map(ok(_)))),
    Method.GET / "api" / "mine" / string("id") -> handler((raw: String, r: Request) => as("lines-get", r) { e =>
      for
        i <- pathId(raw).orElse(refuse(Status.NotFound, notYours))
        s <- store.get(e, i).someOrElseZIO(refuse(Status.NotFound, notYours))
      yield ok(s)
    }),
    Method.POST / "api" / "mine"     -> handler((r: Request) => as("lines-create", r) { e =>
      for
        s <- script(r)
        i <- store.create(e, s.title, s.text)
      yield saved(i, s)
    }),
    Method.PUT / "api" / "mine" / string("id") -> handler((raw: String, r: Request) => as("lines-update", r) { e =>
      for
        i <- pathId(raw).orElse(refuse(Status.NotFound, notYours))
        s <- script(r)
        _ <- store.update(e, i, s.title, s.text).filterOrElse(identity)(refuse(Status.NotFound, notYours))
      yield saved(i, s)
    }),
    Method.DELETE / "api" / "mine" / string("id") -> handler((raw: String, r: Request) => as("lines-delete", r) { e =>
      for
        i <- pathId(raw).orElse(refuse(Status.NotFound, notYours))
        _ <- store.delete(e, i).filterOrElse(identity)(refuse(Status.NotFound, notYours))
      yield Response.json("{}")
    }),
  ) ++ web.routes
