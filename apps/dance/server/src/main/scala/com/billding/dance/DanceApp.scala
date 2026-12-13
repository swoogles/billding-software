package com.billding.dance

import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** Move the Butte, at dance.<domain>: one tidy page for the show — the countdown, the dates for
  * the pieces you're in, rehearsals left, the leaders' teaching videos, links and to-dos. The
  * WhatsApp group stays where news lands first; this is the organized view.
  */
object DanceApp extends HostedApp:
  val name      = "dance"
  val subdomain = "dance"
  override val title       = "Move the Butte"
  override val description = "Countdown, schedule, videos and to-dos for the show"
  // Anyone can read the page, so a shared link just works; saving your picks to your account
  // takes signing in (an emailed link or Google is enough). Signed out, picks stay on the device.
  val access    = Access.SignedIn
  override val openToVisitors = true

  val web = WebApp(
    folder          = "dance",
    name            = "Move the Butte",
    shortName       = "Butte",
    description     = "Countdown, schedule, videos and to-dos for Move the Butte.",
    themeColor      = "#7a3ff2",
    backgroundColor = "#f7f4ff",
  )

  val Schema = "dance"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      ds <- context.database(Schema)
      routes <- Api.routes(ds)
      google <- GoogleSubscriptions.start(context, ds)
    yield google ++ routes
