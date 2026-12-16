package com.billding.platform.pwa

import zio.http.*

/** A page drawn on the server, with no browser code, that still looks like every other app:
  * /platform.css, the app bar (wordmark, All apps, Sign out) and the main column. `body` must
  * already be escaped (see `escape`).
  */
object StaticPage:
  def apply(appName: String, title: String, body: String, signedIn: Boolean = true, head: String = ""): Response =
    val links =
      if signedIn then """<span class="bar-links"><a class="bar-icon all-apps" href="/auth/apps" aria-label="All apps" title="All apps"><img src="/all-apps.svg" width="28" height="28" alt=""></a><a class="link" href="/auth/logout">Sign out</a></span>"""
      else ""
    Response(
      body = Body.fromString(
        s"""<!doctype html>
           |<html lang="en">
           |<head>
           |  <meta charset="utf-8">
           |  <meta name="viewport" content="width=device-width, initial-scale=1">
           |  <title>${escape(title)}</title>
           |  <link rel="stylesheet" href="${WebApp.PlatformCssPath}">$head
           |</head>
           |<body>
           |<header class="bar"><a class="wordmark" href="/">${escape(appName)}</a>$links</header>
           |<main>
           |$body
           |</main>
           |</body>
           |</html>
           |""".stripMargin
      )
    ).addHeader(Header.ContentType(MediaType.text.html, charset = Some(Charsets.Utf8)))

  /** The routes a static page needs besides itself: the shared stylesheet. */
  val routes: Routes[Any, Response] =
    WebApp.launcherIcon ++ Routes(Method.GET / "platform.css" -> handler(WebApp.resource("platform", "platform.css", MediaType.text.css)))

  def escape(s: String): String =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;").replace("'", "&#39;")
