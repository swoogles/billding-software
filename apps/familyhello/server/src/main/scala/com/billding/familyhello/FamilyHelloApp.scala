package com.billding.familyhello

import com.billding.platform.hosting.{Access, AppContext, HostedApp, SignedInUser}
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
        // Response.html(String) escapes its input, so the page goes out as a raw text/html body.
        Method.GET / "" -> handler((request: Request) =>
          Response(body = Body.fromString(page(context.publicUrl, SignedInUser.email(request))))
            .addHeader(Header.ContentType(MediaType.text.html, charset = Some(Charsets.Utf8)))
        ),
        Method.GET / "api" / "health" -> handler(Response.json("""{"app":"familyhello","status":"ok"}""")),
      ) ++ FamilyHelloMcp.routes
    )

  private def escape(s: String) =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;")

  private def page(publicUrl: String, email: Option[String]): String =
    s"""<!doctype html>
       |<html lang="en">
       |<head>
       |  <meta charset="utf-8">
       |  <meta name="viewport" content="width=device-width, initial-scale=1">
       |  <title>Hello, family</title>
       |</head>
       |<body style="font-family: system-ui, sans-serif; max-width: 32rem; margin: 3rem auto; padding: 0 1rem;">
       |  <h1>Hello, family</h1>
       |  <p>You're signed in as <strong>${escape(email.getOrElse("nobody"))}</strong>.</p>
       |  <p>This placeholder app is served at <code>${escape(publicUrl)}</code>.</p>
       |  <p><a href="/auth/logout">Sign out</a></p>
       |</body>
       |</html>
       |""".stripMargin
