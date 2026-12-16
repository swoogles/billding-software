package com.billding.platform.auth

import com.billding.platform.hosting.{Access, AppContext, HostConfig, HostedApp, SignedInUser}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** The page at the base domain itself (billdingsoftware.com): every app the signed-in person may
  * open, as links. Anyone signed in reaches it; what it lists depends on their grants, so a family
  * member sees the family apps and an OpenSpaces attendee sees OpenSpaces.
  */
final class Launcher(core: AuthCore, host: HostConfig, apps: List[HostedApp]) extends HostedApp:
  val name      = Launcher.Name
  val subdomain = ""
  val access    = Access.SignedIn
  override val title = "Billding Software"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    core.locations.start(host).map(locationRoutes =>
      Routes(Method.GET / "" -> handler((r: Request) => page(r))) ++ locationRoutes ++ Launcher.web.routes)

  /** The apps this person may open, alphabetical by title. */
  def openableBy(email: String): UIO[List[HostedApp]] =
    ZIO.filter(apps.filter(app => app.listed && app.name != name).sortBy(_.title.toLowerCase)) { app =>
      app.access match
        case Access.Public => ZIO.succeed(true)
        case _ =>
          core.app(app.name).fold(ZIO.succeed(false))(registered =>
            core.allows(email, registered).catchAllCause(cause =>
              ZIO.logWarningCause(s"Couldn't check access to ${app.name}; leaving it out", cause)
                @@ ZIOAspect.annotated("stage", "launcher") as false
            )
          )
    }

  private def page(request: Request): UIO[Response] =
    SignedInUser.email(request) match
      // The gate lets nobody through unsigned; only defence in depth.
      case None => ZIO.succeed(Response.status(Status.Unauthorized))
      case Some(email) =>
        openableBy(email).map { openable =>
          val links =
            if openable.isEmpty then
              """<p>Nothing here for this account yet. Ask Bill for access, or sign in with another account.</p>"""
            else
              openable.map { app =>
                val description = Option(app.description).filter(_.nonEmpty).fold("")(d => s"""<span class="muted">${Web.escape(d)}</span>""")
                s"""<a class="button app" href="${Web.escape(host.publicUrl(app.subdomain))}/"><strong>${Web.escape(app.title)}</strong>$description</a>"""
              }.mkString("\n")
          val admin = if core.isAdmin(email) then s"""<a class="button" href="${core.authUrl}/admin">Manage who can use what</a>""" else ""
          Web.page(
            title,
            head = Launcher.InstallHead,
            body = s"""<p class="muted">Signed in as ${Web.escape(email)}</p>
               |$links
               |<a class="button" href="/auth/location">Location sharing</a>
               |$admin
               |<a class="button" href="${AuthCore.LogoutPath}">Sign out</a>""".stripMargin,
          )
        }

object Launcher:
  val Name = "launcher"

  /** Installable, so the list of apps can sit on a Home Screen. Its files are in
    * `resources/launcher/`. The page is drawn on the server, so the offline copy is the list as
    * last seen.
    */
  val web = WebApp(
    folder = "launcher",
    name = "Billding Software",
    shortName = "Billding",
    description = "All of our apps in one place.",
    themeColor = "#26303d",
    backgroundColor = "#26303d",
    shell = Nil,
    // Drawn on the server for each person: a saved release would show a stale list of apps.
    updates = WebApp.Updates.OnLaunch,
  )

  /** There's no client script here, so the page registers the service worker itself, skipping
    * localhost as platform/client's Pwa does.
    */
  val InstallHead: String =
    s"""
       |  <meta name="theme-color" content="${web.themeColor}">
       |  <meta name="apple-mobile-web-app-capable" content="yes">
       |  <meta name="apple-mobile-web-app-title" content="${web.shortName}">
       |  <link rel="icon" href="/icon.svg" type="image/svg+xml">
       |  <link rel="apple-touch-icon" href="/icons/apple-touch-180.png">
       |  <link rel="manifest" href="${WebApp.ManifestPath}" crossorigin="use-credentials">
       |  <script>
       |    if ('serviceWorker' in navigator && !location.hostname.endsWith('localhost'))
       |      navigator.serviceWorker.register('/sw.js').catch((e) => console.warn('service worker: registration failed: ' + e))
       |  </script>""".stripMargin

  /** What the auth server registers for the launcher, before the launcher itself can be built
    * (it needs the finished AuthCore to check grants).
    */
  val registration: HostedApp = new HostedApp:
    override val servesMcp = true
    val name      = Name
    val subdomain = ""
    val access    = Access.SignedIn
    def routes(context: AppContext) = ZIO.succeed(Routes.empty)
