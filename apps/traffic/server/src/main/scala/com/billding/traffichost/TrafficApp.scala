package com.billding.traffichost

import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** Embouteillage, the traffic simulator, at traffic.<domain>. The browser runs the interactive
  * simulation. The MCP tool uses the same model for a fixed comparison of ring roads.
  */
object TrafficApp extends HostedApp:
  val name      = "traffic"
  val subdomain = "traffic"
  override val title       = "Embouteillage"
  override val description = "A traffic simulator: watch jams form, then cause some"
  val access    = Access.Public
  override val agentReads = List(
    AppRead.data("compare_ring_traffic", "Compare 30 seconds of simulated traffic on quiet, busy and jammed rings.")(compareRings),
  )

  private lazy val compareRings: String =
    import com.billding.SampleSceneCreation
    import com.billding.physics.Spatial
    import squants.space.Kilometers
    import squants.time.Milliseconds
    import zio.json.*
    import zio.json.ast.Json
    val scenes = new SampleSceneCreation(Spatial((0.5, 0, 0, Kilometers)))(using Milliseconds(100))
    List(scenes.quietRing, scenes.busyRing, scenes.jammedRing).map { preset =>
      val end = (1 to 300).foldLeft(preset.scene)((s, _) => s.updateWithSpeedLimit(s.speedLimit))
      Json.Obj("preset" -> Json.Str(preset.name), "vehicles" -> Json.Num(end.renderables.size),
        "completedLaps" -> Json.Num(end.completed), "seconds" -> Json.Num(30))
    }.toJson

  /** Where the files are on the classpath, shared with every other app's. */
  val Folder = "traffic"

  /** Where the build puts the client's bundle (see build.sbt). */
  val BundlePath = "client.js"

  /** Installable and usable offline: each release is saved whole and offered as "Update app". */
  val web = WebApp(
    folder          = Folder,
    name            = "Embouteillage Traffic Simulator",
    shortName       = "Traffic",
    description     = description,
    themeColor      = "#23282f",
    backgroundColor = "#23282f",
    shell           = List(s"/$BundlePath", "/css/controls.css", "/images/sedan.svg"),
  )

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    ZIO.succeed(web.routes ++ web.files)
