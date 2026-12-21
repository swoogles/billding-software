package co.wtf.openspaces.auth

import co.wtf.openspaces.{Person, Ticket}
import zio.*

/** What a ticket was issued for: who, what central sign-in let them do when it was issued (the
  * socket has no headers of its own), and whether it only watches the schedule.
  */
final case class TicketGrant(owner: Person, access: Access, scheduleOnly: Boolean)

/** Issues single-use WebSocket tickets, each bound to the user it was issued for. */
case class AuthenticatedTicketService(
  tickets: Ref[Map[Ticket, TicketGrant]]):

  def create(owner: Person, access: Access, scheduleOnly: Boolean = false): UIO[Ticket] =
    for
      ticket <- Random.nextUUID.map(Ticket(_))
      _      <- tickets.update(_ + (ticket -> TicketGrant(owner, access, scheduleOnly)))
    yield ticket

  /** Consume a ticket, returning what it was issued for. */
  def use(ticket: Ticket): IO[String, TicketGrant] =
    tickets
      .modify(existing => (existing.get(ticket), existing - ticket))
      .someOrFail("Ticket is not valid or has already been used.")

object AuthenticatedTicketService:
  val layer: ULayer[AuthenticatedTicketService] =
    ZLayer.fromZIO(Ref.make(Map.empty[Ticket, TicketGrant]).map(AuthenticatedTicketService(_)))
