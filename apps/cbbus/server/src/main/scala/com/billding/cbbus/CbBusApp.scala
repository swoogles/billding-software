package com.billding.cbbus

import com.billding.platform.hosting.{Access, AppContext, AppRead, AppView, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** The unofficial Crested Butte RTA bus schedule, at bus.<domain>. The browser and MCP tools
  * share one timetable. The page runs locally from the files in `resources/cbbus/`.
  * Every page path gets the page itself: plans and times travel in the query string.
  */
object CbBusApp extends HostedApp:
  val name      = "cbbus"
  val subdomain = "bus"
  override val title       = "CB Buses"
  override val description = "Crested Butte bus times and trip planning, offline"
  val access    = Access.Public
  override val agentTools = CbBusTools.all
  override val agentViews = List(AppView("next-bus", "The trip as the CB Buses app shows it, with other departure times", nextBusView))

  /** The page `next_bus`'s view runs: the PWA's stylesheets and `agentview.js`, nothing else.
    * Script and stylesheets use absolute URLs: a host may block `<base>`, which then leaves the
    * view blank (Claude on Android did). `data-app-url` tells the script where the app lives. */
  private def nextBusView(base: String): String =
    s"""<!doctype html>
       |<html lang="en">
       |<head>
       |<meta charset="utf-8">
       |<meta name="viewport" content="width=device-width, initial-scale=1">
       |<base href="$base/">
       |<title>CB Buses</title>
       |<link rel="stylesheet" href="$base/styling/popup_nojs.css">
       |<link rel="stylesheet" href="$base/platform.css">
       |<link rel="stylesheet" href="$base/styling/style.css">
       |<style>
       |  /* The app fills the screen; a view is as tall as its content, or reporting its size would grow it forever. */
       |  html, body, #app { margin: 0; min-height: 0 !important; height: auto !important; }
       |  .AgentView { padding: 8px 12px 12px; }
       |  .AgentView-actions { display: flex; justify-content: space-between; align-items: center; gap: 12px; margin-top: 8px; }
       |  .AgentView-hint { font-size: 0.8rem; opacity: 0.7; }
       |  .AgentView-save { white-space: nowrap; text-decoration: none; }
       |  .AgentView-notice { padding: 8px 12px; border-radius: 8px; background: rgba(127, 127, 127, 0.15); }
       |</style>
       |</head>
       |<body>
       |<div id="app" data-app-url="$base"></div>
       |<script src="$base/agentview.js"></script>
       |</body>
       |</html>
       |""".stripMargin
  override val agentReads = List(
    AppRead.data("northbound_timetable", "Scheduled departures by stop toward Crested Butte, Mountain time.")(timetable(crestedbutte.RTA.Northbound.fullSchedule)),
    AppRead.data("southbound_timetable", "Scheduled departures by stop toward Gunnison, Mountain time.")(timetable(crestedbutte.RTA.Southbound.fullSchedule)),
  )

  private def timetable(route: crestedbutte.NamedRoute): String =
    import zio.json.*
    import zio.json.ast.Json
    route.routeWithTimes.allStops.toList.map { stop =>
      val point = crestedbutte.RtaStops.point(stop.location, route.componentName == crestedbutte.RTA.Southbound.componentName)
      Json.Obj("stopId" -> Json.Str(point.id), "latitude" -> Json.Num(point.gps.latitude),
        "longitude" -> Json.Num(point.gps.longitude), "stop" -> Json.Str(s"${stop.location.name} ${stop.location.altName}".trim),
        "times" -> Json.Arr(Chunk.fromIterable(stop.times.map(t => Json.Str(t.toString)))))
    }.toJson

  /** Where the files are on the classpath, shared with every other app's. */
  val Folder = "cbbus"

  /** Installable and usable with no signal. Each release is downloaded whole before it's offered
    * as "Update app", so a bus stop with one bar never leaves a half-updated timetable.
    */
  val web = WebApp(
    folder          = Folder,
    name            = "RTA Buses",
    shortName       = "RTA Buses",
    description     = "UNOFFICIAL RTA bus app. Not affiliated with the RTA.",
    themeColor      = "#444444",
    backgroundColor = "#444444",
    shell           = OfflineFiles.shell,
    orientation     = Some("portrait"),
  )

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    ZIO.succeed(web.routes ++ web.files)
