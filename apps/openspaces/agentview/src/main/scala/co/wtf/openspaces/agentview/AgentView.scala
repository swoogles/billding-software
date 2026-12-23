package co.wtf.openspaces.agentview

import com.billding.platform.client.Heartbeat
import com.billding.platform.client.AgentHost
import co.wtf.openspaces.{ConnectionStatusUI, Person, RoomSlot, ScheduleSnapshot, Ticket, WebSocketMessageFromClient, WebSocketMessageFromServer}
import co.wtf.openspaces.WebSocketMessageFromServer.{ActivityActionConfirmedMessage, DiscussionActionConfirmedMessage, LightningTalkActionConfirmedMessage}
import co.wtf.openspaces.activities.ActivityState
import co.wtf.openspaces.components.LinearScheduleView
import co.wtf.openspaces.discussions.DiscussionState
import co.wtf.openspaces.lighting_talks.LightningTalkState
import com.raquo.laminar.api.L.{*, given}
import neotype.unwrap
import org.scalajs.dom
import zio.json.*
import zio.json.ast.Json

import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{Failure, Success}

/** The OpenSpaces schedule as an MCP Apps view.
  *
  * It renders the web app's own `LinearScheduleView` (same components, same `app.css`) from a
  * [[ScheduleSnapshot]] that it asks the host for through the app-only `schedule_state` tool.
  * Nothing here votes or edits: the view is read-only, and points to the web app for that.
  */
object AgentView:

  /** What the app-only `live_ticket` tool returns. */
  private case class LiveTicket(ticket: String, url: String) derives JsonDecoder

  private enum Status:
    case Connecting
    case Ready
    case Failed(message: String)

  /** The schedule's components expect a live connection; the view has none, so every action is
    * refused, and the refusal is shown as a hint to open the web app.
    */
  private object ReadOnly extends ConnectionStatusUI:
    private val error = Var(Option.empty[String])
    val userErrorSignal: Signal[Option[String]] = error.signal
    def reportError(message: String): Unit = error.set(Some("This view is read-only: open OpenSpaces to vote or edit."))
    def clearError(): Unit = error.set(None)
    def checkReady(): Boolean = false

  private def tool(name: String): String = AgentHost.data("prefix").getOrElse("") + name

  def main(args: Array[String]): Unit =
    val snapshot = Var(Option.empty[ScheduleSnapshot])
    val status = Var[Status](Status.Connecting)
    val host = AgentHost()
    val appUrl = AgentHost.appUrl + "/"

    val viewer = Var(Person(""))
    // Seeded from the snapshot, then kept current by the live updates the web app also gets.
    val discussions = Var(DiscussionState.empty)
    val activities = Var(ActivityState.empty)
    val lightningTalks = Var(LightningTalkState.empty)
    val live = Var(false)

    val apply: WebSocketMessageFromServer => Unit = {
      case DiscussionActionConfirmedMessage(event)    => discussions.update(_(event))
      case ActivityActionConfirmedMessage(event)      => activities.update(_(event))
      case LightningTalkActionConfirmedMessage(event) => lightningTalks.update(_(event))
      case _                                          => () // votes' Slack counts, locations, auth: not shown here
    }

    val app =
      div(
        cls := "AgentView",
        div(
          cls := "AgentView-header",
          div(
            cls := "AgentView-title",
            "OpenSpaces schedule",
            child.maybe <-- live.signal.map(on => Option.when(on)(span(cls := "AgentView-live", "● Live"))),
          ),
          a(
            cls := "AgentView-open",
            href := appUrl,
            "Open the app",
            onClick.preventDefault --> (_ => host.openLink(appUrl)),
          ),
        ),
        child.maybe <-- ReadOnly.userErrorSignal.map(_.map(message => div(cls := "AgentView-notice", message))),
        child <-- status.signal.map {
          case Status.Connecting      => div(cls := "AgentView-notice", "Loading the schedule…")
          case Status.Failed(message) => div(cls := "AgentView-notice AgentView-notice--error", s"Couldn't load the schedule: $message")
          case Status.Ready           => emptyNode
        },
        LinearScheduleView(
          $discussionState = discussions.signal,
          $lightningTalkState = lightningTalks.signal,
          $activityState = activities.signal,
          topicUpdates = _ => ReadOnly.reportError(""),
          sendActivityAction = _ => ReadOnly.reportError(""),
          name = viewer.signal,
          isAdmin = Signal.fromValue(false),
          setErrorMsg = Observer.empty,
          connectionStatus = ReadOnly,
          unscheduledMenuState = Var(Option.empty[RoomSlot]),
        ),
      )

    renderOnDomContentLoaded(AgentHost.root, app)

    val loaded =
      for
        _      <- host.start("openspaces-schedule", "inline", "fullscreen")
        result <- host.callTool(tool("schedule_state"))
      yield decode(result)

    loaded.onComplete {
      case Success(Right(value)) =>
        value.you.foreach(viewer.set)
        snapshot.set(Some(value))
        discussions.set(value.discussionState)
        activities.set(value.activityState)
        lightningTalks.set(value.lightningTalkState)
        status.set(Status.Ready)
        follow(host, apply, live, attempt = 0)
      case Success(Left(message)) => status.set(Status.Failed(message))
      case Failure(error)         => status.set(Status.Failed(error.getMessage))
    }

  /** Follow the app's WebSocket with a ticket from `live_ticket`, as the web app does; on a drop,
    * get a new ticket and reconnect, backing off up to 30 seconds. Only listens.
    */
  private def follow(host: AgentHost, apply: WebSocketMessageFromServer => Unit, live: Var[Boolean], attempt: Int): Unit =
    def retry(): Unit =
      live.set(false)
      val delay = math.min(30000, 2000 * (1 << math.min(attempt, 4)))
      dom.window.setTimeout(() => follow(host, apply, live, attempt + 1), delay)
    host
      .callTool(tool("live_ticket"))
      .map(_.flatMap(_.as[LiveTicket].toOption))
      .onComplete {
        case Success(Some(ticket)) =>
          val socket = new dom.WebSocket(ticket.url)
          var over   = false
          lazy val heartbeat: Heartbeat = Heartbeat(() => { end(); socket.close() })
          // Once, whether it closed or went silent (its close event may come much later).
          def end(): Unit = if !over then { over = true; heartbeat.stop(); retry() }
          heartbeat.opening()
          socket.onopen = _ =>
            heartbeat.opened()
            val hello: WebSocketMessageFromClient = WebSocketMessageFromClient.TicketMessage(Ticket(java.util.UUID.fromString(ticket.ticket)))
            socket.send(hello.toJson)
            live.set(true)
          socket.onmessage = event =>
            if !over then
              event.data.toString.fromJson[WebSocketMessageFromServer].foreach {
                case WebSocketMessageFromServer.KeepAliveMessage => heartbeat.beat()
                case message                                    => heartbeat.heard(); apply(message)
              }
          socket.onclose = _ => end()
        case _ => retry()
      }

  private def decode(result: Option[Json]): Either[String, ScheduleSnapshot] =
    result match
      case None          => Left("the schedule_state result had no structured content")
      case Some(content) => content.as[ScheduleSnapshot]
