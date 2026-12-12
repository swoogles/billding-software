package com.billding.cbbus

import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** The unofficial Crested Butte RTA bus schedule, at bus.<domain>. Everything happens in the
  * browser from the bundled timetable, so this only serves the app's files from `resources/cbbus/`.
  * Every page path gets the page itself: plans and times travel in the query string.
  */
object CbBusApp extends HostedApp:
  val name      = "cbbus"
  val subdomain = "bus"
  override val title       = "CB Buses"
  override val description = "Crested Butte bus times and trip planning, offline"
  val access    = Access.Public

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
