package co.wtf.openspaces

import co.wtf.openspaces.auth.{AuthenticatedTicketService, Profiles, RequestIdentity}
import co.wtf.openspaces.db.UserRepository
import co.wtf.openspaces.slack.SlackNotifier
import neotype.unwrap
import zio.*
import zio.http.*

/** WebSocket tickets, for whoever central sign-in verified (see [[RequestIdentity]]), carrying
  * what it lets them do. Getting one is also where someone first becomes an OpenSpaces user.
  */
case class TicketRoutesApp(
  ticketService: AuthenticatedTicketService,
  profiles: Profiles):

  val routes =
    Routes(
      // The Authorization header the client still sends is ignored: identity comes from the gate.
      RandomActionApi.ticketGet.implement { _ =>
        RequestIdentity.current.get
          .someOrFail(new Exception("No signed-in person for this request"))
          .tap(person => profiles.ensureUser(person.unwrap))
          .flatMap(person => RequestIdentity.access.get.flatMap(ticketService.create(person, _)))
          .tapError(err => ZIO.logWarning(s"Refusing ticket: ${err.getMessage}") @@ ZIOAspect.annotated("stage", "ticket"))
          // The endpoint declares no error type, so a refusal surfaces as a 500.
          .orDie
      },
    )

object TicketRoutesApp:
  val layer = ZLayer.fromFunction(TicketRoutesApp.apply _)

/** The web app's own routes: its static files and tickets. Sign-in is central (auth.<domain>). */
case class ApplicationState(ticketRoutesApp: TicketRoutesApp):
  val routes = StaticFileRoutes.routes ++ ticketRoutesApp.routes

object ApplicationState:
  val layer = ZLayer.fromFunction(ApplicationState.apply _)
