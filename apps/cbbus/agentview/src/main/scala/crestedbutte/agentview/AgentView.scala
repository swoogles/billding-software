package crestedbutte.agentview

import com.billding.platform.client.AgentHost
import com.raquo.laminar.api.L.{*, given}
import crestedbutte.{Plan, RouteSegment, UrlEncoding}
import crestedbutte.laminar.Components

/** `next_bus` as an MCP Apps view: the trip as the PWA's own plan row, from the same bundle
  * and stylesheets, with its time wheel to scroll to earlier or later departures. The other times
  * come from the timetable compiled into this script, so scrolling needs no round trip.
  *
  * The view can't write the PWA's storage: it runs on the AI host's sandbox origin, not
  * bus.<domain>. "Save to CB Buses" opens a link that adds the chosen trip to the device's plan.
  */
object AgentView:

  def main(args: Array[String]): Unit =
    val host = AgentHost()
    val segment = Var(Option.empty[RouteSegment])
    val chosen = Var(Option.empty[RouteSegment])
    val problem = Var(Option.empty[String])

    def saveUrl(s: RouteSegment) = s"${AgentHost.appUrl}/?plan=${UrlEncoding.encode(Plan(List(s)))}&add=1"

    val app =
      div(
        cls := "AgentView",
        child <-- segment.signal.combineWith(problem.signal).map {
          case (_, Some(message)) => div(cls := "AgentView-notice", message)
          case (None, None)       => div(cls := "AgentView-notice", "Loading the trip…")
          case (Some(s), None) =>
            div(
              Components.RouteLegElement(
                s,
                addingNewRoute = Var(false),
                scheduleSelector = Observer.empty,
                legDeleter = Observer.empty,
                segmentUpdater = chosen.writer.contramap(Some(_)),
                segmentAppender = Observer.empty,
                editable = false,
              ),
              div(
                cls := "AgentView-actions",
                span(cls := "AgentView-hint", "Tap a time to switch"),
                a(
                  cls := "button AgentView-save",
                  href <-- chosen.signal.map(c => saveUrl(c.getOrElse(s))),
                  "Save to CB Buses",
                  onClick.preventDefault --> (_ => host.openLink(saveUrl(chosen.now().getOrElse(s)))),
                ),
              ),
            )
        },
      )

    // The host sends the tool's result once the view is ready; `plan` is the trip, encoded as in
    // the PWA's share links.
    host.onToolResult { content =>
      val trip = content.asObject.flatMap(_.get("plan")).flatMap(_.asString)
        .flatMap(raw => UrlEncoding.decodePlan(raw).toOption).flatMap(_.routeSegments.headOption)
      trip match
        case Some(s) => segment.set(Some(s)); chosen.set(Some(s))
        case None    => problem.set(Some("No direct bus between those stops."))
    }

    renderOnDomContentLoaded(AgentHost.root, app)

    host.start("cbbus-next-bus", "inline")
