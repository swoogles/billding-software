package com.billding.traffichost

import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** Embouteillage, the traffic simulator, at traffic.<domain>. It all runs in the browser, so
  * this only serves the page and its files from `resources/traffic/`.
  */
object TrafficApp extends HostedApp:
  val name      = "traffic"
  val subdomain = "traffic"
  override val title       = "Embouteillage"
  override val description = "A traffic simulator: watch jams form, then cause some"
  val access    = Access.Public

  /** Where the files are on the classpath, shared with every other app's. */
  val Folder = "traffic"

  /** Where the build puts the client's bundle (see build.sbt). */
  val BundlePath = "main.js"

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
