package co.wtf.openspaces

import co.wtf.openspaces.discussions.{DiscussionAction, DiscussionActionConfirmed}
import co.wtf.openspaces.hackathon.{HackathonProjectAction, HackathonProjectActionConfirmed}
import co.wtf.openspaces.lighting_talks.{LightningTalkAction, LightningTalkActionConfirmed}
import co.wtf.openspaces.activities.{ActivityAction, ActivityActionConfirmed}
import co.wtf.openspaces.location.{LocationAction, LocationActionConfirmed}
import neotype.*
import neotype.given
import neotype.interop.zioschema.given
import neotype.interop.ziojson.given
import zio.schema.*
import zio.json.*

import java.time.{LocalDate, LocalDateTime}
import java.util.UUID

sealed trait WebSocketMessage derives Schema, JsonCodec

case class Ticket(uuid: UUID) derives Schema, JsonCodec

enum WebSocketMessageFromClient extends WebSocketMessage derives Schema, JsonCodec:
  case TicketMessage(ticket: Ticket)
  case DiscussionActionMessage(action: DiscussionAction)
  case LightningTalkActionMessage(action: LightningTalkAction)
  case HackathonProjectActionMessage(action: HackathonProjectAction)
  case ActivityActionMessage(action: ActivityAction)
  case LocationActionMessage(action: LocationAction)

enum WebSocketMessageFromServer extends WebSocketMessage derives Schema, JsonCodec:
  case DiscussionActionConfirmedMessage(event: DiscussionActionConfirmed)
  case LightningTalkActionConfirmedMessage(event: LightningTalkActionConfirmed)
  case HackathonProjectActionConfirmedMessage(event: HackathonProjectActionConfirmed)
  case ActivityActionConfirmedMessage(event: ActivityActionConfirmed)
  case LocationActionConfirmedMessage(event: LocationActionConfirmed)
  case KeepAliveMessage
  case SlackReplyCountsMessage(counts: SlackReplyCounts)

/** Someone OpenSpaces knows and the name to show for them (their GitHub profile name, from
  * central sign-in, or their login). Who may do what is central sign-in's business.
  */
case class KnownPerson(
  username: String,
  displayName: Option[String],
) derives Schema, JsonCodec

/** Reply counts for all entity types, keyed by entity ID (as String for JSON compatibility) */
case class SlackReplyCounts(
  discussions: Map[String, Int],
  lightningTalks: Map[String, Int],
  hackathonProjects: Map[String, Int],
  activities: Map[String, Int],
) derives JsonCodec
