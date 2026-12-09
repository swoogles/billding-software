package com.billding.platform.pwa

import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json

/** What makes an app installable on a phone or tablet and open with no signal, so each app states
  * a few facts instead of keeping its own manifest and service worker.
  *
  * The app's files live on the classpath under `resources/<folder>/`: `index.html`, `client.js`,
  * `app.css`, `icon.svg`, and the PNG icons in `icons/` (made from `icon.svg` by
  * `tools/pwa-icons.mjs`). `routes` serves the manifest, the service worker and the icons; the
  * app's client calls `Pwa.registerServiceWorker()` from `platform/client`.
  */
final case class WebApp(
  /** Where the files are on the classpath, e.g. "feasts". Also names the offline cache. */
  folder: String,
  /** The full name, e.g. "Family Feasts". */
  name: String,
  /** Under the Home Screen icon, about 12 characters at most. */
  shortName: String,
  description: String,
  /** The browser bar's color around the app. */
  themeColor: String,
  /** The splash screen's color while it opens. */
  backgroundColor: String,
  /** Files kept for opening offline, besides the page itself, the icon and the manifest. */
  shell: List[String] = List("/client.js", "/app.css"),
  /** Appears in the phone's share sheet; shared links arrive at `GET /share?title&text&url`. */
  acceptsShares: Boolean = false,
):
  import WebApp.*

  def resource(path: String, contentType: MediaType, extra: Header*): Response =
    WebApp.resource(folder, path, contentType, extra*)

  /** The page itself: every path the client routes gets this. */
  def page: Response = resource("index.html", MediaType.text.html)

  def manifest: String =
    val icons = Json.Arr(
      icon("/icons/icon-192.png", "192x192"),
      icon("/icons/icon-512.png", "512x512"),
      icon("/icons/maskable-512.png", "512x512", Some("maskable")),
    )
    val share = Option.when(acceptsShares)(
      "share_target" -> Json.Obj(
        "action" -> Json.Str(SharePath),
        "method" -> Json.Str("GET"),
        "params" -> Json.Obj("title" -> Json.Str("title"), "text" -> Json.Str("text"), "url" -> Json.Str("url")),
      )
    )
    Json.Obj(Chunk(
      "id"               -> Json.Str("/"),
      "name"             -> Json.Str(name),
      "short_name"       -> Json.Str(shortName),
      "description"      -> Json.Str(description),
      "start_url"        -> Json.Str("/"),
      "scope"            -> Json.Str("/"),
      "display"          -> Json.Str("standalone"),
      "background_color" -> Json.Str(backgroundColor),
      "theme_color"      -> Json.Str(themeColor),
      "icons"            -> icons,
    ) ++ Chunk.fromIterable(share)).toJsonPretty

  /** Everything the service worker keeps; the page is stored under "/". */
  def shellFiles: List[String] = ("/" :: shell ::: List("/icon.svg", ManifestPath)).distinct

  def serviceWorker: String =
    ServiceWorkerTemplate
      .replace("__CACHE__", s"$folder-shell-v1")
      .replace("__SHELL__", shellFiles.map(_.toJson).mkString("[", ", ", "]"))

  /** The manifest, service worker and icons. Mount them alongside the app's own routes. */
  def routes: Routes[Any, Response] = Routes(
    Method.GET / "manifest.webmanifest" -> handler(
      Response(body = Body.fromString(manifest), headers = Headers(Header.ContentType(MediaType("application", "manifest+json"))))
    ),
    // Never cached by the browser, so a new version is picked up on the next launch.
    Method.GET / "sw.js" -> handler(
      Response(body = Body.fromString(serviceWorker), headers = Headers(Header.ContentType(MediaType.application.javascript), Header.CacheControl.NoCache))
    ),
    Method.GET / "icon.svg" -> handler(resource("icon.svg", MediaType.image.`svg+xml`)),
    Method.GET / "icons" / string("file") -> handler((file: String, _: Request) =>
      if file.matches("""[a-z0-9-]+\.png""") then resource(s"icons/$file", MediaType.image.png) else Response.status(Status.NotFound)
    ),
  )

object WebApp:
  val ManifestPath = "/manifest.webmanifest"
  val SharePath    = "/share"

  private def icon(src: String, sizes: String, purpose: Option[String] = None): Json =
    Json.Obj(Chunk("src" -> Json.Str(src), "sizes" -> Json.Str(sizes), "type" -> Json.Str("image/png")) ++
      Chunk.fromIterable(purpose.map(p => "purpose" -> Json.Str(p))))

  /** A file from `resources/<folder>/`, or 404 if there's none. */
  def resource(folder: String, path: String, contentType: MediaType, extra: Header*): Response =
    Option(getClass.getClassLoader.getResourceAsStream(s"$folder/$path")) match
      case Some(in) =>
        val bytes = try in.readAllBytes() finally in.close()
        Response(body = Body.fromArray(bytes), headers = Headers(Header.ContentType(contentType) +: extra))
      case None => Response.text("Not found").status(Status.NotFound)

  // Pages and the app's own files come from the network when it answers within a few seconds, so
  // everyone gets each new version on their next launch, and from the saved copy otherwise. Data
  // is the app's business (most keep it in localStorage), so the API is never cached here.
  private val ServiceWorkerTemplate =
    """// Generated by platform/pwa (WebApp.scala): the app opens with no signal.
      |const CACHE = '__CACHE__'
      |const SHELL = __SHELL__
      |const PATIENCE_MS = 3500
      |
      |self.addEventListener('install', (event) => {
      |  event.waitUntil(
      |    caches.open(CACHE).then((cache) => cache.addAll(SHELL)).then(() => self.skipWaiting()),
      |  )
      |})
      |
      |self.addEventListener('activate', (event) => {
      |  event.waitUntil(
      |    caches.keys()
      |      .then((keys) => Promise.all(keys.filter((key) => key !== CACHE).map((key) => caches.delete(key))))
      |      .then(() => self.clients.claim()),
      |  )
      |})
      |
      |function shellKey(request) {
      |  // Every page is the same app; the router picks the view.
      |  return request.mode === 'navigate' ? '/' : new URL(request.url).pathname
      |}
      |
      |async function fromNetwork(request) {
      |  const response = await fetch(request)
      |  // Only a real copy of our own file is kept: not a sign-in redirect, not an error page.
      |  if (response.ok && response.type === 'basic' && !response.redirected) {
      |    const copy = response.clone()
      |    caches.open(CACHE).then((cache) => cache.put(shellKey(request), copy))
      |  }
      |  return response
      |}
      |
      |self.addEventListener('fetch', (event) => {
      |  const request = event.request
      |  const url = new URL(request.url)
      |  if (request.method !== 'GET' || url.origin !== self.location.origin) return
      |  if (url.pathname.startsWith('/api/') || url.pathname.startsWith('/auth/') || url.pathname === '/sw.js') return
      |  const isShell = request.mode === 'navigate' || SHELL.includes(url.pathname) || url.pathname.startsWith('/icons/')
      |  if (!isShell) return
      |
      |  event.respondWith((async () => {
      |    const network = fromNetwork(request)
      |    const saved = await caches.match(shellKey(request))
      |    if (!saved) return network
      |    // A slow signal waits only so long before the saved copy is used.
      |    const timeout = new Promise((resolve) => setTimeout(() => resolve(saved), PATIENCE_MS))
      |    return Promise.race([network.catch(() => saved), timeout])
      |  })())
      |})
      |""".stripMargin
