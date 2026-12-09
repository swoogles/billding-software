package com.billding.lines

import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, AppContext, HostedApp, SignedInUser}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*
import zio.json.*

import java.sql.Connection
import java.util.UUID
import javax.sql.DataSource
import scala.util.Try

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
    Set("/", "/client.js", "/app.css", "/icon.svg", "/sw.js", WebApp.ManifestPath, WebApp.PlatformCssPath) ++
      Set("icon-192", "icon-512", "maskable-512", "apple-touch-180").map(i => s"/icons/$i.png") ++
      Plays.all.map(p => Plays.path(p.id))

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      settings <- ZIO.fromEither(DbSettings.fromEnv(sys.env)).mapError(configError).tapError(logConfigError)
      pool     <- Database.pool(settings.inSchema(Schema))
      _        <- Database.migrate(pool, Schema)
    yield Api(ScriptStore(pool)).routes

  private def configError(problem: String) = IllegalStateException(s"Lines settings: $problem")
  private def logConfigError(e: Throwable)  = ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage" -> "lines-config", "app" -> "lines")

/** Scripts people added, each visible to its owner alone. */
final class ScriptStore(ds: DataSource):
  private def withConnection[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause => ZIO.logErrorCause("Lines query failed", cause) @@ ZIOAspect.annotated("stage" -> s"lines-$stage", "app" -> "lines"))

  def list(owner: String): Task[List[MyScriptInfo]] =
    withConnection("list") { c =>
      val q = c.prepareStatement("SELECT id, title, updated_at FROM scripts WHERE owner = ? ORDER BY updated_at DESC")
      q.setString(1, owner)
      val rs  = q.executeQuery()
      val out = List.newBuilder[MyScriptInfo]
      while rs.next() do out += MyScriptInfo(rs.getObject(1, classOf[UUID]).toString, rs.getString(2), rs.getTimestamp(3).toInstant.toString)
      out.result()
    }

  def get(owner: String, id: UUID): Task[Option[MyScript]] =
    withConnection("get") { c =>
      val q = c.prepareStatement("SELECT title, body, updated_at FROM scripts WHERE id = ? AND owner = ?")
      q.setObject(1, id); q.setString(2, owner)
      val rs = q.executeQuery()
      Option.when(rs.next())(MyScript(id.toString, rs.getString(1), rs.getString(2), rs.getTimestamp(3).toInstant.toString))
    }

  def create(owner: String, title: String, body: String): Task[UUID] =
    withConnection("create") { c =>
      val id = UUID.randomUUID()
      val in = c.prepareStatement("INSERT INTO scripts (id, owner, title, body) VALUES (?, ?, ?, ?)")
      in.setObject(1, id); in.setString(2, owner); in.setString(3, title); in.setString(4, body)
      in.executeUpdate()
      id
    }

  /** False if it isn't theirs (or doesn't exist). */
  def update(owner: String, id: UUID, title: String, body: String): Task[Boolean] =
    withConnection("update") { c =>
      val up = c.prepareStatement("UPDATE scripts SET title = ?, body = ?, updated_at = now() WHERE id = ? AND owner = ?")
      up.setString(1, title); up.setString(2, body); up.setObject(3, id); up.setString(4, owner)
      up.executeUpdate() == 1
    }

  def delete(owner: String, id: UUID): Task[Boolean] =
    withConnection("delete") { c =>
      val d = c.prepareStatement("DELETE FROM scripts WHERE id = ? AND owner = ?")
      d.setObject(1, id); d.setString(2, owner)
      d.executeUpdate() == 1
    }

final class Api(store: ScriptStore):
  import LinesApp.web

  /** Big enough for any play (Hamlet is about 180 KB). */
  val MaxScript = 600_000

  private def error(status: Status, message: String) = Response.json(Map("error" -> message).toJson).status(status)

  private def as(stage: String, request: Request)(f: String => Task[Response]): UIO[Response] =
    SignedInUser.email(request).map(com.billding.platform.hosting.Emails.canonical) match
      case None => ZIO.succeed(error(Status.Unauthorized, "Sign in to keep your own scripts."))
      case Some(email) =>
        f(email).catchAll(e =>
          (ZIO.logErrorCause(s"Lines request failed: ${e.getMessage}", Cause.fail(e)) @@ ZIOAspect.annotated("stage" -> stage, "app" -> "lines"))
            .as(error(Status.InternalServerError, "Something went wrong. Try again."))
        )

  private def id(raw: String): Option[UUID] = Try(UUID.fromString(raw)).toOption

  /** The script's title and character count, or why it can't be saved. */
  private def check(request: Request): Task[Either[Response, (String, String, Int)]] =
    request.body.asString.map(_.fromJson[SaveScript]).map {
      case Left(_) => Left(error(Status.BadRequest, "That request didn't make sense."))
      case Right(SaveScript(text)) if text.length > MaxScript => Left(error(Status.BadRequest, "That script is too long (600 KB at most)."))
      case Right(SaveScript(text)) =>
        val script = Script.parse(text)
        if script.characters.isEmpty then
          Left(error(Status.BadRequest, "No speeches found. Start each speech with the speaker's name in capitals and a colon, like HAMLET: To be, or not to be."))
        else Right((script.title.take(200), text, script.characters.size))
    }

  private val notFound = error(Status.NotFound, "That isn't one of yours.")

  private def play(file: String): Response =
    Plays.all.find(p => s"${p.id}.txt" == file).fold(Response.status(Status.NotFound))(p =>
      web.resource(s"plays/${p.id}.txt", MediaType.text.plain)
    )

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""                  -> handler(web.page),
    Method.GET / "client.js"         -> handler(web.resource("client.js", MediaType.application.javascript)),
    Method.GET / "app.css"           -> handler(web.resource("app.css", MediaType.text.css)),
    Method.GET / "plays" / string("file") -> handler((f: String, _: Request) => play(f)),
    Method.GET / "api" / "mine"      -> handler((r: Request) => as("lines-list", r)(e => store.list(e).map(l => Response.json(l.toJson)))),
    Method.GET / "api" / "mine" / string("id") -> handler((raw: String, r: Request) => as("lines-get", r) { e =>
      id(raw).fold(ZIO.succeed(notFound))(i => store.get(e, i).map(_.fold(notFound)(s => Response.json(s.toJson))))
    }),
    Method.POST / "api" / "mine"     -> handler((r: Request) => as("lines-create", r) { e =>
      check(r).flatMap {
        case Left(response)           => ZIO.succeed(response)
        case Right((title, text, n))  => store.create(e, title, text).map(i => Response.json(Saved(i.toString, title, n).toJson))
      }
    }),
    Method.PUT / "api" / "mine" / string("id") -> handler((raw: String, r: Request) => as("lines-update", r) { e =>
      (id(raw), ()) match
        case (None, _) => ZIO.succeed(notFound)
        case (Some(i), _) =>
          check(r).flatMap {
            case Left(response)          => ZIO.succeed(response)
            case Right((title, text, n)) => store.update(e, i, title, text).map(if _ then Response.json(Saved(i.toString, title, n).toJson) else notFound)
          }
    }),
    Method.DELETE / "api" / "mine" / string("id") -> handler((raw: String, r: Request) => as("lines-delete", r) { e =>
      id(raw).fold(ZIO.succeed(notFound))(i => store.delete(e, i).map(if _ then Response.json("{}") else notFound))
    }),
  ) ++ web.routes
