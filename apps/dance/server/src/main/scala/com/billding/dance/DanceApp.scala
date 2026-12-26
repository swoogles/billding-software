package com.billding.dance

import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp, ObjectStore}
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

  /** Pages that upload to and download from the video bucket directly. One list for both, since
    * a local run sets the bucket's rules too.
    */
  private val BrowserOrigins = List(
    "https://dance.billdingsoftware.com", "http://dance.localhost:8080",
    // The Blood versions of this app, Sayings and DistributedDiscussion, whose files go to this bucket the same way.
    "https://dance.blood.billdingsoftware.com", "http://dance.localhost:8090",
    "https://sayings.blood.billdingsoftware.com", "http://sayings.localhost:8090",
    "https://discuss.blood.billdingsoftware.com", "http://discuss.localhost:8090",
  )

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      ds <- context.database(Schema)
      // The schedule is the Blood version's now (dance/schedule.json, `billding schedule --apply` there), so
      // this one no longer writes Butte.scala over it at startup.
      bucket <- context.setting(ObjectStore.fromEnv(context.env))
      store = bucket.map(ObjectStore(_, if context.isLocal then "local/dance" else "dance"))
      _ <- store.fold(context.warn("dance: no video bucket (fly storage create); adding videos is off")) { s =>
             s.allowBrowsers((context.publicUrl :: BrowserOrigins).distinct)
               .catchAll(e => context.warn(s"dance: couldn't let browsers use the video bucket: ${e.getMessage}"))
           }
      routes <- Api.routes(ds, store, moved = !context.isLocal)
      google <- GoogleSubscriptions.start(context, ds)
    yield google ++ routes
