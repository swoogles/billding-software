package com.billding.platform.auth

import com.billding.platform.hosting.{Access, AppContext, HostConfig, HostedApp, SignedInUser}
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
    ZIO.succeed(Routes(Method.GET / "" -> handler((r: Request) => page(r))))

  /** The apps this person may open, in the order the host lists them. */
  def openableBy(email: String): UIO[List[HostedApp]] =
    ZIO.filter(apps.filterNot(_.name == name)) { app =>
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
                val description = Option(app.description).filter(_.nonEmpty).fold("")(d => s"""<br><span class="muted">${Web.escape(d)}</span>""")
                s"""<a class="button" href="${Web.escape(host.publicUrl(app.subdomain))}/"><strong>${Web.escape(app.title)}</strong>$description</a>"""
              }.mkString("\n")
          val admin = if core.isAdmin(email) then s"""<a class="button" href="${core.authUrl}/admin">Manage who can use what</a>""" else ""
          clearOldRedirects(request,
            Web.page(
              title,
              s"""<p class="muted">Signed in as ${Web.escape(email)}</p>
                 |$links
                 |$admin
                 |<a class="button" href="${AuthCore.LogoutPath}">Sign out</a>""".stripMargin,
            )
          )
        }

  /** Browsers that knew the old Netlify site cached a permanent apex -> www redirect (and early
    * versions of this host sent a permanent www -> apex), so the bare addresses loop forever in
    * them. The first time a browser reaches this page by any other way (e.g. /?x), it is told to
    * drop the site's cache, cached redirects included. Cookies are kept, so nobody is signed out;
    * a cookie remembers it was done, because clearing again would also drop app bundles.
    */
  private def clearOldRedirects(request: Request, page: Response): Response =
    if request.cookie(Launcher.CacheClearedCookie).isDefined then page
    else
      page.addHeader(Header.Custom("Clear-Site-Data", "\"cache\""))
        .addCookie(Web.cookie(Launcher.CacheClearedCookie, "1", 3650.days, core.secureCookies))

object Launcher:
  val Name = "launcher"
  val CacheClearedCookie = "bs_cache_cleared"

  /** What the auth server registers for the launcher, before the launcher itself can be built
    * (it needs the finished AuthCore to check grants).
    */
  val registration: HostedApp = new HostedApp:
    val name      = Name
    val subdomain = ""
    val access    = Access.SignedIn
    def routes(context: AppContext) = ZIO.succeed(Routes.empty)
