package com.billding.traffichost

import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

/** Embouteillage, the traffic simulator, at traffic.<domain>. It all runs in the browser, so
  * this only serves the page and its files from `resources/traffic/`.
  */
object TrafficApp extends HostedApp:
  val name      = "traffic"
  val subdomain = "traffic"
  override val title       = "Embouteillage"
  override val description = "A traffic simulator: watch jams form, then cause some"
  val access    = Access.Public

  /** Where the files are on the classpath, shared with every other app's. */
  val Folder = "traffic"

  /** Where the build puts the client's bundle (see build.sbt). */
  val BundlePath = "main.js"

  /** Installable and usable offline: each release is saved whole and offered as "Update app". */
  val web = WebApp(
    folder          = Folder,
    name            = "Embouteillage Traffic Simulator",
    shortName       = "Traffic",
    description     = description,
    themeColor      = "#23282f",
    backgroundColor = "#23282f",
    shell           = List(s"/$BundlePath", "/css/controls.css", "/images/sedan.svg"),
  )

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    ZIO.succeed(web.routes ++ Routes(Method.GET / trailing -> handler((path: Path, _: Request) => serve(path))))

  /** The file at `path`, the page for `/` (and any other path that isn't a file), and 404 for a
    * missing file.
    */
  def serve(path: Path): Response =
    val segments = path.segments.filter(_.nonEmpty)
    if segments.exists(s => s == ".." || s == "." || s.contains('\\')) then Response.status(Status.NotFound)
    else
      val rel = segments.mkString("/")
      if rel.isEmpty || !segments.last.contains('.') then
        web.resource("index.html", MediaType.text.html, Header.CacheControl.NoCache)
      else
        contentType(rel) match
          case Some(kind) => web.resource(rel, kind)
          case None       => Response.status(Status.NotFound)

  private def contentType(rel: String): Option[MediaType] =
    rel.substring(rel.lastIndexOf('.') + 1).toLowerCase match
      case "html" => Some(MediaType.text.html)
      case "js"   => Some(MediaType.application.javascript)
      case "map"  => Some(MediaType.application.json)
      case "css"  => Some(MediaType.text.css)
      case "svg"  => Some(MediaType.image.`svg+xml`)
      case "png"  => Some(MediaType.image.png)
      case _      => None
