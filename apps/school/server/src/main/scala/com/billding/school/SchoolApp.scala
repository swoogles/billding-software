package com.billding.school

import com.billding.platform.claude.{Claude, ClaudeError}
import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, AppContext, HostedApp, SignedInUser}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*
import zio.json.*

import java.time.{LocalDate, YearMonth, ZoneId}
import scala.util.Try

/** Things from our daughter's school, at school.family.<domain>. First up: what's for lunch, read
  * from the district's monthly menu PDF, so we can see the coming days at a glance.
  */
object SchoolApp extends HostedApp:
  val name      = "school"
  val subdomain = "school.family"
  override val title       = "School"
  override val description = "What's for lunch at school, and more to come"
  val access    = Access.Members(Set("family"))

  val Schema = "school"

  /** Installable, opens offline, and takes menu links from the share sheet. */
  val web = WebApp(
    folder          = "school",
    name            = "School",
    shortName       = "School",
    description     = "What's for lunch at school, and more to come.",
    themeColor      = "#1f3a5f",
    backgroundColor = "#1f3a5f",
    acceptsShares   = true,
  )

  /** The school's days run on Gunnison time. */
  val Zone: ZoneId = ZoneId.of("America/Denver")

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      settings <- ZIO.fromEither(DbSettings.fromEnv(sys.env)).mapError(configError).tapError(logConfigError)
      claude   <- ZIO.fromEither(Claude.fromEnv(sys.env)).mapError(configError).tapError(logConfigError)
      _        <- claude.fold(ZIO.logWarning("Reading lunch menus is off: ANTHROPIC_API_KEY is not set") @@ ZIOAspect.annotated("stage", "school-config"))(_ =>
                    ZIO.logInfo(s"Reading lunch menus with ${Claude.Haiku}")
                  )
      pool     <- Database.pool(settings.inSchema(Schema))
      _        <- Database.migrate(pool, Schema)
    yield Api(MenuStore(pool), claude.map(MenuReader(_))).routes

  private def configError(problem: String) = IllegalStateException(s"School settings: $problem")
  private def logConfigError(e: Throwable)  = ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage", "school-config")

final class Api(store: MenuStore, reader: Option[MenuReader]):
  import SchoolApp.web

  private val page = handler(web.page)

  private def json(status: Status, error: String) = Response.json(Map("error" -> error).toJson).status(status)

  private def handle(stage: String)(effect: Task[Response]): UIO[Response] =
    effect.catchAll(e =>
      (ZIO.logErrorCause(s"School request failed: ${e.getMessage}", Cause.fail(e)) @@ ZIOAspect.annotated("stage", stage))
        .as(json(Status.InternalServerError, "something went wrong"))
    )

  private def lunch: Task[Response] =
    for
      today        <- Clock.localDateTime.map(_ => LocalDate.now(SchoolApp.Zone))
      found        <- store.lunch(today.minusDays(1))
      (days, menus) = found
    yield Response.json(Lunch(days, menus, MenuReader.MenuPage).toJson)

  private final case class AddMenu(url: String)
  private given JsonDecoder[AddMenu] = DeriveJsonDecoder.gen

  /** A month's menu from its link: downloaded, read by Claude, checked, saved. */
  private def addMenu(request: Request): Task[Response] =
    reader match
      case None => ZIO.succeed(json(Status.ServiceUnavailable, "Reading menus is not set up on the server yet."))
      case Some(r) =>
        val by = SignedInUser.email(request).getOrElse("")
        request.body.asString.map(_.fromJson[AddMenu]).flatMap {
          case Left(_) => ZIO.succeed(json(Status.BadRequest, "Send the menu's link."))
          case Right(AddMenu(url)) =>
            (for
              fetched     <- r.fetch(url)
              (link, pdf)  = fetched
              menu        <- r.read(pdf, by)
              _           <- store.save(menu, link, pdf, by).mapError(e => ClaudeError(500, "Read it, but couldn't save it. Try again."))
              _           <- ZIO.logInfo(s"Lunch menu for ${menu.month} saved: ${menu.days.size} days, ${menu.warnings.size} warning(s)") @@
                               ZIOAspect.annotated("stage" -> "school-menu", "warnings" -> menu.warnings.mkString(" | "))
            yield MenuRead(menu.month.toString, menu.days.count(!_.noSchool), menu.days.count(_.noSchool), menu.warnings))
              .tapError(e => ZIO.logWarning(s"Lunch menu not read: ${e.message}") @@ ZIOAspect.annotated("stage" -> "school-menu", "link" -> url.take(300)))
              .fold(e => json(Status.fromInt(e.status), e.message), read => Response.json(read.toJson))
        }

  private def pdf(raw: String): Task[Response] =
    Try(YearMonth.parse(raw)).toOption.fold(ZIO.succeed(Response.status(Status.NotFound)))(month =>
      store.pdf(month).map(_.fold(Response.status(Status.NotFound))(bytes =>
        Response(
          body = Body.fromArray(bytes),
          headers = Headers(Header.ContentType(MediaType.application.pdf), Header.Custom("Content-Disposition", s"""inline; filename="lunch-$month.pdf"""")),
        )
      ))
    )

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""                         -> page,
    Method.GET / "share"                    -> page,
    Method.GET / "client.js"                -> handler(web.resource("client.js", MediaType.application.javascript)),
    Method.GET / "app.css"                  -> handler(web.resource("app.css", MediaType.text.css)),
    Method.GET / "api" / "lunch"            -> handler((_: Request) => handle("school-lunch")(lunch)),
    Method.POST / "api" / "menus"           -> handler((r: Request) => handle("school-menu")(addMenu(r))),
    Method.GET / "menus" / string("month") / "pdf" -> handler((m: String, _: Request) => handle("school-pdf")(pdf(m))),
  ) ++ web.routes
