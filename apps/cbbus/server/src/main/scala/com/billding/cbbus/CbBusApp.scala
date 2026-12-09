package com.billding.cbbus

import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import zio.*
import zio.http.*

/** The unofficial Crested Butte RTA bus schedule, at bus.<domain>. Everything happens in the
  * browser from the bundled timetable, so this only serves the app's files from `resources/cbbus/`.
  * Every page path gets the page itself: plans and times travel in the query string.
  */
object CbBusApp extends HostedApp:
  val name      = "cbbus"
  val subdomain = "bus"
  override val title       = "CB Buses"
  override val description = "Crested Butte bus times and trip planning, offline"
  val access    = Access.Public

  /** Where the files are on the classpath, shared with every other app's. */
  val Folder = "cbbus"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    ZIO.succeed(Routes(Method.GET / trailing -> handler((path: Path, _: Request) => serve(path))))

  /** The file at `path`, the page for any path that isn't a file, and 404 for a missing file. */
  def serve(path: Path): Response =
    val segments = path.segments.filter(_.nonEmpty)
    if segments.exists(s => s == ".." || s == "." || s.contains('\\')) then Response.status(Status.NotFound)
    else
      val rel = segments.mkString("/")
      file(rel).getOrElse {
        // A missing file is a 404; a missing page is the app, which routes it.
        if rel.isEmpty || !segments.last.contains('.') then file("index.html").get
        else Response.status(Status.NotFound)
      }

  private def file(rel: String): Option[Response] =
    if rel.isEmpty then None
    else
      Option(getClass.getClassLoader.getResourceAsStream(s"$Folder/$rel")).map { in =>
        val bytes = try in.readAllBytes() finally in.close()
        Response(body = Body.fromArray(bytes), headers = Headers(Header.ContentType(contentType(rel))) ++ caching(rel))
      }

  /** The page and the worker are always checked with the server, so an update is seen on the
    * next launch; the worker itself decides when the new version takes over.
    */
  private def caching(rel: String): Headers =
    if rel == "index.html" || rel == "sw.js" || rel.endsWith("OneSignalSDKWorker.js") then Headers(Header.CacheControl.NoCache)
    else Headers.empty

  private def contentType(rel: String): MediaType =
    rel.substring(rel.lastIndexOf('.') + 1).toLowerCase match
      case "html"        => MediaType.text.html
      case "js"          => MediaType.application.javascript
      case "map" | "json" => MediaType.application.json
      case "css"         => MediaType.text.css
      case "webmanifest" => MediaType("application", "manifest+json")
      case "ico"         => MediaType.image.`x-icon`
      case "png"         => MediaType.image.png
      case "svg"         => MediaType.image.`svg+xml`
      case _             => MediaType.application.`octet-stream`
