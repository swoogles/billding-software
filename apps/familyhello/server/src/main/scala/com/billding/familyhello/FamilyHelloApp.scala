package com.billding.familyhello

import com.billding.platform.hosting.{Access, AppContext, HostedApp, SignedInUser}
import com.billding.platform.pwa.StaticPage
import com.billding.platform.pwa.StaticPage.escape
import zio.*
import zio.http.*

/** A placeholder family app: the first one behind central sign-in. Kept as small as an app can
  * be, so it also shows the least a new app needs.
  */
object FamilyHelloApp extends HostedApp:
  val name      = "familyhello"
  val subdomain = "hello.family"
  override val title       = "Family hello"
  override val description = "A placeholder for family apps"
  // Anyone granted `group:family` (or this app, or everything) gets in; nobody else does.
  val access    = Access.Members(Set("family"))
  // An MCP server at /mcp: assistants get tokens for this app alone, through auth.<domain>.
  override val servesMcp = true

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    ZIO.succeed(
      Routes(
        // A page drawn on the server, with the bar and styles every app shares.
        Method.GET / "" -> handler((request: Request) => page(context.publicUrl, SignedInUser.email(request))),
        Method.GET / "api" / "health" -> handler(Response.json("""{"app":"familyhello","status":"ok"}""")),
      ) ++ StaticPage.routes ++ FamilyHelloMcp.routes
    )

  private def page(publicUrl: String, email: Option[String]): Response =
    StaticPage(
      appName = "Family hello",
      title = "Hello, family",
      body = s"""<h1>Hello, family</h1>
                |<p>You're signed in as <strong>${escape(email.getOrElse("nobody"))}</strong>.</p>
                |<p class="muted">This placeholder app is served at <code>${escape(publicUrl)}</code>.</p>""".stripMargin,
    )
