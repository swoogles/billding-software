package com.billding.help

import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp, LiveUpdates}
import com.billding.platform.hosting.Requests.*
import com.billding.platform.push.{Vault, WebPush}
import com.billding.platform.pwa.WebApp
import java.util.Base64
import javax.sql.DataSource
import scala.util.Try
import zio.*
import zio.http.*

object HelpApp extends HostedApp:
  val name = "help"
  val subdomain = "help"
  override val title = "Help"
  override val description = "Private check-ins and a personal library."
  val access = Access.Members(Set.empty)
  override val agentTools = HelpTools.all
  override val agentReads = List(
    AppRead.field("my_check_ins", "My private check-in history.", "/api/me", "moments"),
    AppRead.field("my_documents", "List my document titles and IDs.", "/api/me", "documents"),
    AppRead.byId("document_excerpts", "Pass a document id from my_documents to read its excerpts.")(id => s"/api/documents/$id/excerpts"),
    AppRead("my_cards", "My saved cards and highlights.", AppRead.Source.Get("/api/me",
      _.asObject.flatMap(_.get("library")).flatMap(_.asObject).flatMap(_.get("cards")))),
  )
  val Schema = "help"
  val web = WebApp(name, title, title, description, "#21685c", "#f7f6f0", 
    push = Some(WebApp.PushNotice("Have a moment?", url = "/#daily", tag = "daily")))

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    val key = context.env.get("HELP_DATA_KEY").flatMap(s => Try(Vault(Base64.getDecoder.decode(s.trim))).toOption)
    val unavailable = Routes(Method.ANY / trailing -> handler(
      Response.text("Help is waiting for its encryption key.").status(Status.ServiceUnavailable)))
    key match
      case None => context.warn("Help needs a 32-byte base64 HELP_DATA_KEY.").as(unavailable)
      case Some(vault) =>
        context.database(Schema).flatMap(ds => build(ds, vault, context))
          .catchAll(_ => context.warn("Help unavailable. Check its key and database.").as(unavailable))

  def build(ds: DataSource, vault: Vault, context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      live <- LiveUpdates.make[String, String]
      wake <- Queue.sliding[Unit](1)
      push <- WebPush.load(ds, "help", vault, context.publicUrl)
      store = Store(ds, vault)
      _ <- {
        for
          now <- Clock.instant
          due <- store.due(now)
          _ <- ZIO.foreachDiscard(due) { d =>
            context.hasGrant(d.owner).flatMap { allowed =>
              ZIO.when(allowed) {
                live.publish(d.owner, "daily") *>
                  ZIO.foreachDiscard(d.endpoint)(url => push.send(url).catchAll(_ => ZIO.logWarning("Help push failed")))
              }
            }
          }
          next <- store.earliest
          wait <- next match
            case None => ZIO.succeed(Duration.Infinity)
            case Some(t) => Clock.instant.map(n => Duration.fromMillis(math.max(0L, t.toEpochMilli - n.toEpochMilli)))
          _ <- wake.take.timeout(wait)
        yield ()
      }.catchAll(_ => ZIO.sleep(1.minute)).forever.forkScoped
    yield
      def api(req: Request)(f: String => Task[Response]): UIO[Response] =
        as("help", req) { owner =>
          if req.headers.get("Origin").exists(_ != context.publicUrl) || req.headers.get("Sec-Fetch-Site").contains("cross-site") then
            refuse(Status.Forbidden, "Open Help to continue.")
          else f(owner)
        }.map(_.addHeader("Cache-Control", "private, no-store"))

      def pdf(owner: String, raw: String): Task[Array[Byte]] =
        for
          id <- pathId(raw, "document")
          result <- store.document(owner, id)
          bytes <- ZIO.fromOption(result).orElse(refuse(Status.NotFound, "Document not found."))
        yield bytes

      Routes(
        Method.GET / "" -> handler(web.page),
        Method.GET / "api" / "me" -> handler((req: Request) => api(req)(owner => store.load(owner).map(ok(_)))),
        Method.GET / "api" / "key" -> handler((req: Request) => api(req)(_ => ZIO.succeed(ok(push.publicKey)))),
        Method.GET / "api" / "live" -> handler((req: Request) =>
          as("help-live", req)(owner =>
            if req.headers.get("Origin").exists(_ != context.publicUrl) then refuse(Status.Forbidden, "Open Help to continue.")
            else live.watch(owner, "hello"))),
        Method.PUT / "api" / "me" / string("revision") -> handler((revision: String, req: Request) => api(req) { owner =>
          for
            change <- body[Change](req)
            now <- Clock.instant
            saved <- store.change(owner, revision, change, now)
            _ <- wake.offer(()).when(change.isInstanceOf[Change.Daily])
          yield ok(saved)
        }),
        Method.PUT / "api" / "documents" / string("revision") -> handler((revision: String, req: Request) => api(req) { owner =>
          for
            upload <- body[Upload](req, 7 * 1024 * 1024)
            parsed <- Documents.parse(upload)
            (document, bytes, excerpts) = parsed
            saved <- store.upload(owner, revision, document, bytes)
          yield ok(Imported(saved, document, excerpts))
        }),
        Method.GET / "api" / "documents" / string("id") -> handler((raw: String, req: Request) => api(req) { owner =>
          pdf(owner, raw).map { bytes =>
            Response(body = Body.fromArray(bytes)).addHeader("Content-Type", "application/pdf")
            .addHeader("Content-Disposition", "attachment; filename=\"document.pdf\"")
            .addHeader("X-Content-Type-Options", "nosniff")
          }
        }),
        Method.GET / "api" / "documents" / string("id") / "excerpts" -> handler((raw: String, req: Request) =>
          api(req)(owner => pdf(owner, raw).flatMap(Documents.excerpts).map(ok(_)))),
      ) ++ web.routes
