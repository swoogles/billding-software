package co.wtf.openspaces

import co.wtf.openspaces.auth.{AdminConfig, AuthenticatedTicketService, RequestIdentity}
import co.wtf.openspaces.db.UserRepository
import co.wtf.openspaces.slack.SlackNotifier
import neotype.unwrap
import zio.*
import zio.http.*

/** WebSocket tickets, for whoever central sign-in verified (see [[RequestIdentity]]).
  *
  * Getting a ticket is also where someone first becomes an OpenSpaces user: they are recorded,
  * unapproved, and an admin hears about it in Slack, as GitHub sign-in used to do.
  */
case class TicketRoutesApp(
  ticketService: AuthenticatedTicketService,
  userRepository: UserRepository,
  slackNotifier: SlackNotifier,
  adminConfig: AdminConfig):

  /** The person's display name until they have a better one: a GitHub login as it is, an email
    * address without its domain.
    */
  private def displayName(person: Person): String = person.unwrap.takeWhile(_ != '@')

  private def register(person: Person): Task[Unit] =
    for
      result <- userRepository.upsert(person.unwrap, Some(displayName(person)))
      _      <- ZIO.when(result.isNewUser && !result.user.approved && !adminConfig.isAdmin(person.unwrap))(
                  slackNotifier.notifyAccessRequest(person.unwrap, Some(displayName(person)))
                )
    yield ()

  val routes =
    Routes(
      // The Authorization header the client still sends is ignored: identity comes from the gate.
      RandomActionApi.ticketGet.implement { _ =>
        RequestIdentity.current.get
          .someOrFail(new Exception("No signed-in person for this request"))
          .tap(register)
          .flatMap(person => ticketService.create(person))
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
