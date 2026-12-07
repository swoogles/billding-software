package com.billding.platform.auth

import zio.*
import zio.http.*
import TestBrowser.location

/** A fake browser for tests: a cookie jar per host, and requests that carry the right cookies,
  * as a real browser does.
  */
final class Browser(routes: Routes[Any, Response], jar: Ref[Map[String, Map[String, String]]]):
  def send(request: Request): ZIO[Scope, Nothing, Response] =
    val hostname = request.url.host.getOrElse("")
    for
      cookies  <- jar.get.map(_.getOrElse(hostname, Map.empty))
      withHost  = request.addHeader(Header.Host(hostname, request.url.port))
      withJar   = if cookies.isEmpty then withHost
                  else withHost.addHeader(Header.Cookie(NonEmptyChunk.fromIterable(
                    Cookie.Request(cookies.head._1, cookies.head._2),
                    cookies.tail.map((n, v) => Cookie.Request(n, v)),
                  )))
      response <- routes.runZIO(withJar)
      _        <- jar.update { all =>
                    val updated = response.headers.getAll(Header.SetCookie).foldLeft(all.getOrElse(hostname, Map.empty)) { (cs, set) =>
                      val c = set.value
                      if c.maxAge.contains(Duration.Zero) || c.content.isEmpty then cs - c.name else cs.updated(c.name, c.content)
                    }
                    all.updated(hostname, updated)
                  }
    yield response

  /** A page load, as a browser makes it when following a link or redirect. */
  def get(url: String): ZIO[Scope, Nothing, Response] =
    send(Request.get(URL.decode(url).toOption.get).addHeader("Sec-Fetch-Mode", "navigate"))

  /** A page's own fetch (not a navigation). */
  def fetch(url: String): ZIO[Scope, Nothing, Response] =
    send(Request.get(URL.decode(url).toOption.get).addHeader("Sec-Fetch-Mode", "cors"))

  /** Follows redirects, returning the last response and every URL visited. */
  def browse(url: String, seen: List[String] = Nil): ZIO[Scope, Nothing, (Response, List[String])] =
    get(url).flatMap { r =>
      location(r) match
        // A relative Location resolves against the page that sent it, as in a browser.
        case Some(next) if seen.size < 10 => browse(java.net.URI(url).resolve(next).toString, seen :+ url)
        case _                            => ZIO.succeed((r, seen :+ url))
    }

  def postForm(url: String, fields: (String, String)*): ZIO[Scope, Nothing, Response] =
    send(Request.post(URL.decode(url).toOption.get, Body.fromURLEncodedForm(Form(fields.map(FormField.simpleField(_, _))*))))

  def cookies(hostname: String): UIO[Map[String, String]] = jar.get.map(_.getOrElse(hostname, Map.empty))

  def setCookie(hostname: String, name: String, value: String): UIO[Unit] =
    jar.update(all => all.updated(hostname, all.getOrElse(hostname, Map.empty).updated(name, value)))



object TestBrowser:
  def browser(routes: Routes[Any, Response]): UIO[Browser] =
    Ref.make(Map.empty[String, Map[String, String]]).map(Browser(routes, _))

  def location(r: Response): Option[String] =
    if r.status.isRedirection then r.headers.get("Location") else None

  def text(r: Response): UIO[String] = r.body.asString.orDie
