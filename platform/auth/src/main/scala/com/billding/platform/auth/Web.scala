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

  /** platform/pwa's /platform.css, inlined so every sign-in page looks like the apps it leads to. */
  private lazy val sharedCss: String =
    Option(getClass.getResourceAsStream("/platform/platform.css"))
      .map(in => try String(in.readAllBytes(), "UTF-8") finally in.close())
      .getOrElse("")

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
           |$sharedCss
           |    main { max-width: 30rem; padding-top: 1.5rem; }
           |    h1 { overflow-wrap: anywhere; }
           |    h2 { margin-top: 1.8rem; }
           |    p { margin: 0 0 .75rem; }
           |    .muted { font-size: .9rem; }
           |    a.button, main > button, form > button { display: flex; width: 100%; margin: .6rem 0; }
           |    a.button { flex-direction: column; align-items: stretch; text-align: center; padding: .6rem 1rem; }
           |    a.button.app { text-align: left; border-radius: 14px; font-weight: 400; }
           |    a.button.app strong { font-size: 1.05rem; }
           |    a.button.app .muted { font-size: .9rem; }
           |    form button { font: inherit; font-weight: 600; min-height: var(--tap); padding: 0 1rem; border-radius: 999px; cursor: pointer;
           |      border: 1px solid var(--accent); background: var(--accent); color: var(--on-accent); }
           |    input { margin: .3rem 0; }
           |    table { width: 100%; border-collapse: collapse; } td { padding: .3rem 0; vertical-align: middle; }
           |    td form button { margin: 0; min-height: 0; padding: .3rem .7rem; }
           |    .notice { padding: .6rem .8rem; background: var(--soft); border: 1px solid var(--soft-line); border-radius: 12px; }
           |    a.button.person { text-align: left; }
           |    .card form { display: inline-block; margin: .4rem .4rem 0 0; }
           |    .card button { width: auto; margin: 0; }
           |    .card .go button, .switch.on button { background: var(--accent); color: var(--on-accent); border-color: var(--accent); }
           |    .card button, .switch button { background: var(--surface); color: var(--fg); border-color: var(--line); }
           |    .row { display: flex; align-items: center; justify-content: space-between; gap: .8rem; padding: .7rem 0; border-bottom: 1px solid var(--line); }
           |    .row form { margin: 0; flex: none; }
           |    .switch button { width: 4.5rem; margin: 0; }
           |    details { margin: 1.2rem 0; } summary { cursor: pointer; }
           |    label.choice { display: block; padding: .3rem 0; }
           |    label.choice input { width: auto; min-height: 0; }
           |  </style>
           |</head>
           |<body>
           |<main>
           |  <h1>${escape(title)}</h1>
           |  $body
           |</main>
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
