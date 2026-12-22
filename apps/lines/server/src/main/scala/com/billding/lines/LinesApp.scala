package com.billding.lines

import com.augustnagro.magnum.*
import com.billding.platform.db.{Sql, database}
import com.billding.platform.db.Pg.given
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp, Requests, SignedInUser}
import com.billding.platform.hosting.Requests.{body, ok, pathId, refuse, valid}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*
import zio.json.*

import java.time.Instant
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
    db.connect("list") {
      sql"SELECT id, title, updated_at FROM scripts WHERE owner = $owner ORDER BY updated_at DESC".query[(UUID, String, Instant)].run().toList
        .map((id, title, at) => MyScriptInfo(id.toString, title, at.toString))
    }

  def get(owner: String, id: UUID): Task[Option[MyScript]] =
    db.connect("get") {
      sql"SELECT title, body, updated_at FROM scripts WHERE id = $id AND owner = $owner".query[(String, String, Instant)].run().headOption
        .map((title, body, at) => MyScript(id.toString, title, body, at.toString))
    }

  def create(owner: String, title: String, body: String): Task[UUID] =
    db.connect("create") {
      val id = UUID.randomUUID()
      sql"INSERT INTO scripts (id, owner, title, body) VALUES ($id, $owner, $title, $body)".update.run()
      id
    }

  /** False if it isn't theirs (or doesn't exist). */
  def update(owner: String, id: UUID, title: String, body: String): Task[Boolean] =
    db.connect("update") {
      sql"UPDATE scripts SET title = $title, body = $body, updated_at = now() WHERE id = $id AND owner = $owner".update.run() == 1
    }

  def delete(owner: String, id: UUID): Task[Boolean] =
    db.connect("delete")(sql"DELETE FROM scripts WHERE id = $id AND owner = $owner".update.run() == 1)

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
