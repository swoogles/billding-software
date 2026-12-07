package com.billding.familyhello

import com.billding.platform.hosting.{AppContext, HostedApp}
import zio.*
import zio.http.*

/** A placeholder family app: the second app on the host, and the first one central auth will
  * protect. Kept as small as an app can be, so it also shows the least a new app needs.
  */
object FamilyHelloApp extends HostedApp:
  val name      = "familyhello"
  val subdomain = "hello.family"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    ZIO.succeed(
      Routes(
        // Response.html(String) escapes its input, so the page goes out as a raw text/html body.
        Method.GET / "" -> handler(
          Response(body = Body.fromString(page(context.publicUrl)))
            .addHeader(Header.ContentType(MediaType.text.html, charset = Some(Charsets.Utf8)))
        ),
        Method.GET / "api" / "health" -> handler(Response.json("""{"app":"familyhello","status":"ok"}""")),
      )
    )

  private def page(publicUrl: String): String =
    s"""<!doctype html>
       |<html lang="en">
       |<head>
       |  <meta charset="utf-8">
       |  <meta name="viewport" content="width=device-width, initial-scale=1">
       |  <title>Hello, family</title>
       |</head>
       |<body style="font-family: system-ui, sans-serif; max-width: 32rem; margin: 3rem auto; padding: 0 1rem;">
       |  <h1>Hello, family</h1>
       |  <p>This placeholder app is served at <code>$publicUrl</code>.</p>
       |</body>
       |</html>
       |""".stripMargin
