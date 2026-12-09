package com.billding.platform.auth

import zio.*
import zio.http.*

/** Small helpers for the sign-in pages and cookies. */
private[auth] object Web:

  def escape(s: String): String =
    s.flatMap {
      case '<'  => "&lt;"
      case '>'  => "&gt;"
      case '&'  => "&amp;"
      case '"'  => "&quot;"
      case '\'' => "&#39;"
      case c    => c.toString
    }

  def encode(s: String): String = java.net.URLEncoder.encode(s, "UTF-8")

  /** A small page that reads well on a phone. `body` must already be escaped; `head` is extra
    * markup for the page's head, such as the launcher's install links.
    */
  def page(title: String, body: String, status: Status = Status.Ok, head: String = ""): Response =
    Response(
      status = status,
      body = Body.fromString(
        s"""<!doctype html>
           |<html lang="en">
           |<head>
           |  <meta charset="utf-8">
           |  <meta name="viewport" content="width=device-width, initial-scale=1">
           |  <title>${escape(title)}</title>$head
           |  <style>
           |    body { font-family: system-ui, sans-serif; max-width: 28rem; margin: 2.5rem auto; padding: 0 1rem; line-height: 1.5; }
           |    a.button, button { display: block; width: 100%; box-sizing: border-box; margin: .6rem 0; padding: .8rem;
           |      font-size: 1rem; text-align: center; border: 1px solid #888; border-radius: .5rem; background: #f4f4f4;
           |      color: inherit; text-decoration: none; cursor: pointer; }
           |    input { width: 100%; box-sizing: border-box; padding: .7rem; font-size: 1rem; margin: .3rem 0; }
           |    table { width: 100%; border-collapse: collapse; } td { padding: .3rem 0; vertical-align: middle; }
           |    td form button { margin: 0; padding: .3rem; }
           |    .muted { color: #666; font-size: .9rem; }
           |    h1 { overflow-wrap: anywhere; }
           |    h2 { font-size: 1.1rem; margin-top: 1.6rem; }
           |    .notice { padding: .6rem; background: #fff4d6; border-radius: .4rem; }
           |    a.button.person { text-align: left; }
           |    .card { border: 1px solid #ccc; border-radius: .5rem; padding: .8rem; margin: .6rem 0; }
           |    .card form { display: inline-block; margin: .4rem .4rem 0 0; }
           |    .card button { width: auto; margin: 0; padding: .5rem .8rem; }
           |    .card .go button, .switch.on button { background: #1a7f37; color: #fff; border-color: #1a7f37; }
           |    .row { display: flex; align-items: center; justify-content: space-between; gap: .8rem; padding: .7rem 0; border-bottom: 1px solid #eee; }
           |    .row form { margin: 0; flex: none; }
           |    .switch button { width: 4.5rem; margin: 0; padding: .55rem 0; }
           |    details { margin: 1.2rem 0; } summary { cursor: pointer; }
           |    label.choice { display: block; padding: .3rem 0; }
           |    label.choice input { width: auto; }
           |  </style>
           |</head>
           |<body>
           |  <h1>${escape(title)}</h1>
           |  $body
           |</body>
           |</html>
           |""".stripMargin
      ),
    ).addHeader(Header.ContentType(MediaType.text.html, charset = Some(Charsets.Utf8)))
      .addHeader(Header.Custom("Cache-Control", "no-store"))
      // Sign-in and consent pages must never be framed by another site (clickjacking).
      .addHeader(Header.Custom("X-Frame-Options", "DENY"))
      .addHeader(Header.Custom("Content-Security-Policy", "frame-ancestors 'none'"))

  /** For endpoints MCP clients call from a browser: bearer tokens, no cookies, so any origin. */
  def cors(response: Response): Response =
    response.addHeaders(Headers(
      Header.Custom("Access-Control-Allow-Origin", "*"),
      Header.Custom("Access-Control-Allow-Methods", "GET, POST, DELETE, OPTIONS"),
      Header.Custom("Access-Control-Allow-Headers", "Content-Type, Authorization, MCP-Protocol-Version, Mcp-Session-Id"),
      Header.Custom("Access-Control-Expose-Headers", "WWW-Authenticate, Mcp-Session-Id"),
    ))

  def json(body: String, status: Status = Status.Ok): Response =
    Response(status = status, body = Body.fromString(body))
      .addHeader(Header.ContentType(MediaType.application.json))
      .addHeader(Header.Custom("Cache-Control", "no-store"))

  def jsonError(status: Status, error: String, description: String): Response =
    import zio.json.*
    json(Map("error" -> error, "error_description" -> description).toJson, status)

  /** A redirect that always continues with GET, even after a form POST (unlike 307). */
  def seeOther(location: String): Response =
    Response(status = Status.SeeOther, headers = Headers(Header.Custom("Location", location), Header.Custom("Cache-Control", "no-store")))

  def withQuery(uri: String, params: List[(String, String)]): String =
    uri + (if uri.contains("?") then "&" else "?") + params.map((k, v) => s"${encode(k)}=${encode(v)}").mkString("&")

  def redirect(location: String): Response =
    Response(status = Status.Found, headers = Headers(Header.Custom("Location", location), Header.Custom("Cache-Control", "no-store")))

  def cookie(name: String, value: String, maxAge: Duration, secure: Boolean): Cookie.Response =
    Cookie.Response(
      name, value, path = Some(Path.root), maxAge = Some(maxAge),
      isSecure = secure, isHttpOnly = true, sameSite = Some(Cookie.SameSite.Lax),
    )

  def clearCookie(name: String, secure: Boolean): Cookie.Response = cookie(name, "", Duration.Zero, secure)

  def cookieValue(request: Request, name: String): Option[String] =
    request.cookie(name).map(_.content).filter(_.nonEmpty)

  def query(request: Request, name: String): Option[String] =
    request.queryParam(name).filter(_.nonEmpty)

  def form(request: Request): UIO[String => Option[String]] =
    request.body.asURLEncodedForm.orElseSucceed(Form.empty)
      .map(form => (name: String) => form.get(name).flatMap(_.stringValue).map(_.trim).filter(_.nonEmpty))
