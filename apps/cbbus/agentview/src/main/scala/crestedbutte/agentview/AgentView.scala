package crestedbutte.agentview

import com.raquo.laminar.api.L.{*, given}
import crestedbutte.{Plan, RouteSegment, UrlEncoding}
import crestedbutte.laminar.Components
import org.scalajs.dom
import zio.json.ast.Json

import scala.concurrent.ExecutionContext.Implicits.global

/** `next_bus` as an MCP Apps view: the trip as the PWA's own plan row, from the same bundle
  * and stylesheets, with its time wheel to scroll to earlier or later departures. The other times
  * come from the timetable compiled into this script, so scrolling needs no round trip.
  *
  * The view can't write the PWA's storage: it runs on the AI host's sandbox origin, not
  * bus.<domain>. "Save to CB Buses" opens a link that adds the chosen trip to the device's plan.
  */
object AgentView:

  def main(args: Array[String]): Unit =
    val bridge = HostBridge(dom.window.parent)
    val appUrl = Option(dom.document.getElementById("app").getAttribute("data-app-url")).getOrElse(dom.document.baseURI).stripSuffix("/")
    val segment = Var(Option.empty[RouteSegment])
    val chosen = Var(Option.empty[RouteSegment])
    val problem = Var(Option.empty[String])

    def saveUrl(s: RouteSegment) = s"$appUrl/?plan=${UrlEncoding.encode(Plan(List(s)))}&add=1"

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
                span(cls := "AgentView-hint", "Scroll the times for other buses"),
                a(
                  cls := "button AgentView-save",
                  href <-- chosen.signal.map(c => saveUrl(c.getOrElse(s))),
                  "Save to CB Buses",
                  // A sandboxed view can't navigate: ask the host to open the link.
                  onClick.preventDefault --> (_ =>
                    bridge.request("ui/open-link", Json.Obj("url" -> Json.Str(saveUrl(chosen.now().getOrElse(s)))))),
                ),
              ),
            )
        },
      )

    // The host sends the tool's result once the view is ready; `plan` is the trip, encoded as in
    // the PWA's share links.
    bridge.onNotification("ui/notifications/tool-result") { params =>
      val trip = params.asObject.flatMap(_.get("structuredContent")).flatMap(_.asObject)
        .flatMap(_.get("plan")).flatMap(_.asString)
        .flatMap(raw => UrlEncoding.decodePlan(raw).toOption).flatMap(_.routeSegments.headOption)
      trip match
        case Some(s) => segment.set(Some(s)); chosen.set(Some(s))
        case None    => problem.set(Some("No direct bus between those stops."))
    }

    renderOnDomContentLoaded(dom.document.getElementById("app"), app)

    bridge.request(
      "ui/initialize",
      Json.Obj(
        "appCapabilities" -> Json.Obj("availableDisplayModes" -> Json.Arr(Json.Str("inline"))),
        "appInfo"         -> Json.Obj("name" -> Json.Str("cbbus-next-bus"), "version" -> Json.Str("1.0.0")),
        "protocolVersion" -> Json.Str("2026-01-26"),
      ),
    ).foreach { _ =>
      bridge.notify("ui/notifications/initialized", Json.Obj())
      reportSize(bridge) // only after the handshake, as the spec requires
    }

  /** Hosts size a flexible view from these notifications (spec: Container Dimensions). */
  private def reportSize(bridge: HostBridge): Unit =
    var last = (0, 0)
    val observer = new dom.ResizeObserver((_, _) =>
      val element = dom.document.documentElement
      val size = (element.scrollWidth, element.scrollHeight)
      if size != last then
        last = size
        bridge.notify("ui/notifications/size-changed", Json.Obj("width" -> Json.Num(size._1), "height" -> Json.Num(size._2)))
    )
    observer.observe(dom.document.body)
