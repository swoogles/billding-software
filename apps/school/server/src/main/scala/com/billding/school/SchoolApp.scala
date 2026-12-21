package com.billding.school

import com.billding.platform.llm.{LlmError, Need, Tier, llm}
import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp, Running}
import com.billding.platform.hosting.Requests.*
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
  override val agentReads = List(
    AppRead.get("get_lunch_menu", "School lunches and no-school days by date.", "/api/lunch"),
  )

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

  /** The menus, for other apps in the host to read (TRMNL's lunch of the day). */
  val menus = Running[MenuStore]()

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      llm      <- context.llm("Reading lunch menus", Tier.Cheap, Set(Need.Pdfs))
      pool     <- context.database(Schema)
      store     = MenuStore(pool)
      _        <- menus.started(store)
    yield Api(store, llm.map(MenuReader(_))).routes

final class Api(store: MenuStore, reader: Option[MenuReader]):
  import SchoolApp.web

  private val page = handler(web.page)

  private def lunch: Task[Response] =
    for
      today        <- Clock.localDateTime.map(_ => LocalDate.now(SchoolApp.Zone))
      found        <- store.lunch(today.minusDays(1))
      (days, menus) = found
    yield ok(Lunch(days, menus, MenuReader.MenuPage))

  private final case class AddMenu(url: String)
  private given JsonDecoder[AddMenu] = DeriveJsonDecoder.gen

  /** A month's menu from its link: downloaded, read by the LLM, checked, saved. */
  private def addMenu(request: Request): Task[Response] =
    reader match
      case None => refuse(Status.ServiceUnavailable, "Reading menus is not set up on the server yet.")
      case Some(r) =>
        for
          by      <- me(request)
          url     <- body[AddMenu](request).map(_.url).orElse(refuse(Status.BadRequest, "Send the menu's link."))
          replied <- (for
              fetched     <- r.fetch(url)
              (link, pdf)  = fetched
              menu        <- r.read(pdf, by)
              _           <- store.save(menu, link, pdf, by).mapError(e => LlmError(500, "Read it, but couldn't save it. Try again."))
              _           <- ZIO.logInfo(s"Lunch menu for ${menu.month} saved: ${menu.days.size} days, ${menu.warnings.size} warning(s)") @@
                               ZIOAspect.annotated("stage" -> "school-menu", "warnings" -> menu.warnings.mkString(" | "))
            yield MenuRead(menu.month.toString, menu.days.count(!_.noSchool), menu.days.count(_.noSchool), menu.warnings))
              .tapError(e => ZIO.logWarning(s"Lunch menu not read: ${e.message}") @@ ZIOAspect.annotated("stage" -> "school-menu", "link" -> url.take(300)))
              .fold(e => error(Status.fromInt(e.status), e.message), read => ok(read))
        yield replied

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
    Method.GET / "api" / "lunch"            -> handler((_: Request) => handle("school-lunch")(lunch)),
    Method.POST / "api" / "menus"           -> handler((r: Request) => handle("school-menu")(addMenu(r))),
    Method.GET / "menus" / string("month") / "pdf" -> handler((m: String, _: Request) => handle("school-pdf")(pdf(m))),
  ) ++ web.routes
