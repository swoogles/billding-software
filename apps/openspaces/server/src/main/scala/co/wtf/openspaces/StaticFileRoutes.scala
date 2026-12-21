package co.wtf.openspaces

import com.billding.platform.pwa.WebApp
import zio.http.*

object StaticFileRoutes:

  /** OpenSpaces' facts for the shared service worker and manifest. Its files are under
    * resources/openspaces/, like every app's: its own index.html, client.js and app.css (both
    * built), agentview.js for the MCP schedule view, icons and pictures. The Slack connect pages
    * and the API docs are the server's, never the saved page.
    */
  val web: WebApp = WebApp(
    folder = "openspaces",
    name = "Winter Tech Forum",
    shortName = "WTF",
    description = "Winter Tech Forum Open Spaces Application.",
    themeColor = "#f4f8fc",
    backgroundColor = "#f4f8fc",
    orientation = Some("portrait"),
    serverPages = List("/slack/", "/docs"),
  )

  /** The manifest, service worker, icons, client.js and app.css; then the page at `/`, and any
    * other file of the app's folder (agentview.js, glyphicons, images) by its path.
    */
  val routes: Routes[Any, Response] =
    web.routes ++ Routes(
      // Chrome DevTools probes this endpoint on localhost. Return 204 to avoid noisy not-found logs.
      Method.GET / ".well-known" / "appspecific" / "com.chrome.devtools.json" -> handler(
        Response.status(Status.NoContent),
      ),
    ) ++ web.files
