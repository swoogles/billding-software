package com.billding.dance

import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp}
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
  override val agentTools = DanceTools.all
  override val agentReads = List(
    AppRead.data("get_schedule", "Show events, dates, venues and pieces.") {
      import zio.json.*
      Butte.events.toJson
    },
    AppRead.get("my_preferences", "My selected pieces, checklist and personal tasks.", "/api/me"),
    AppRead.get("list_todos", "To-dos posted by piece leaders.", "/api/todos"),
    AppRead.get("list_videos", "Teaching videos for each piece.", "/api/videos"),
  )
  override val openToVisitors = true
  override val grantGives     = "Makes them a leader of every piece (or pick single pieces in Dance → Settings)"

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
