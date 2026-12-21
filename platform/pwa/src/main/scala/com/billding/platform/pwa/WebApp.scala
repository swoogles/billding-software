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
  * app's client calls `Pwa.Offline.register()` from `platform/client` (or, for an
  * [[WebApp.Updates.OnLaunch]] app, `Pwa.registerServiceWorker()`).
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
  /** How a new version reaches people who already have the app. See [[WebApp.Updates]]. */
  updates: WebApp.Updates = WebApp.Updates.WhenAsked,
  /** Locks the installed app's orientation, e.g. "portrait"; free to rotate by default. */
  orientation: Option[String] = None,
  /** What the service worker shows for a payload-free Web Push (platform/push's `WebPush`): fixed
    * wording, so no account data is in the worker or the push. None: pushes are ignored.
    */
  push: Option[WebApp.PushNotice] = None,
  /** Paths the server answers itself when they're opened as a page, not the app's own pages:
    * an OAuth callback, API docs. Starts of paths, e.g. "/slack/". (A path ending in a file,
    * such as /stage-sheet.pdf, and anything under /api/ and /auth/ always goes to the server.)
    */
  serverPages: List[String] = Nil,
  /** Long-press actions on the Home Screen icon (Android, and desktop Chrome/Edge; iOS ignores
    * them), e.g. "Add to Groceries" opening `/?add=1`. The client reads the URL's parameters.
    */
  shortcuts: List[WebApp.Shortcut] = Nil,
):
  import WebApp.*

  def resource(path: String, contentType: MediaType, extra: Header*): Response =
    WebApp.resource(folder, path, contentType, extra*)

  /** The page itself: every path the client routes gets this. The app's own `index.html` if it
    * has one (for extra `<head>` content), otherwise [[WebApp.defaultPage]], built from these facts.
    */
  def page: Response =
    // Always checked with the server; the service worker decides when a new version takes over.
    if hasResource("index.html") then resource("index.html", MediaType.text.html, Header.CacheControl.NoCache)
    else Response(body = Body.fromString(defaultPage), headers = Headers(Header.ContentType(MediaType.text.html), Header.CacheControl.NoCache))

  /** For an app that runs all in the browser: every GET not answered elsewhere is the app's file
    * at that path (from its resource folder), the page for a path with no extension (the client
    * routes it), or 404 for a missing file.
    */
  def files: Routes[Any, Response] =
    Routes(Method.GET / trailing -> handler((path: Path, _: Request) => file(path)))

  /** See [[files]]. */
  def file(path: Path): Response =
    val segments = path.segments.filter(_.nonEmpty).toList
    if segments.exists(s => s == ".." || s == "." || s.contains('\\')) then Response.status(Status.NotFound)
    else if segments.isEmpty || !segments.last.contains('.') || segments == List("index.html") then page
    else
      val rel = segments.mkString("/")
      resource(rel, WebApp.contentType(rel))

  /** The standard page: name, colors, icons, manifest, /platform.css then /app.css, a Loading…
    * placeholder in `#root` (which `Page.render` in platform/client replaces), and /client.js.
    */
  lazy val defaultPage: String =
    def esc(text: String) = text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;")
    s"""<!doctype html>
       |<html lang="en">
       |<head>
       |  <meta charset="utf-8">
       |  <meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">
       |  <title>${esc(name)}</title>
       |  <meta name="theme-color" content="${esc(themeColor)}">
       |  <meta name="apple-mobile-web-app-capable" content="yes">
       |  <meta name="apple-mobile-web-app-title" content="${esc(shortName)}">
       |  <link rel="icon" href="/icon.svg" type="image/svg+xml">
       |  <link rel="apple-touch-icon" href="/icons/apple-touch-180.png">
       |  <!-- With credentials: the app may sit behind sign-in, and a manifest is fetched without them otherwise. -->
       |  <link rel="manifest" href="$ManifestPath" crossorigin="use-credentials">
       |  <link rel="stylesheet" href="$PlatformCssPath">
       |  <link rel="stylesheet" href="/app.css">
       |</head>
       |<body>
       |  <div id="root"><p class="muted" style="padding: 1rem">Loading…</p></div>
       |  <script type="module" src="/client.js"></script>
       |</body>
       |</html>
       |""".stripMargin

  private def hasResource(path: String): Boolean =
    Option(getClass.getClassLoader.getResource(s"$folder/$path")).isDefined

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
    val shortcutList = Option.when(shortcuts.nonEmpty)("shortcuts" -> Json.Arr(Chunk.fromIterable(shortcuts.map(_.json))))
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
    ) ++ Chunk.fromIterable(share) ++ Chunk.fromIterable(shortcutList) ++ Chunk.fromIterable(orientation.map(o => "orientation" -> Json.Str(o)))).toJsonPretty

  /** Everything the service worker keeps; the page is stored under "/". */
  def shellFiles: List[String] = ("/" :: shell ::: List("/icon.svg", ManifestPath, PlatformCssPath, LauncherIconPath)).distinct

  /** The offline cache's name. With [[Updates.WhenAsked]] it names the release: a digest of the
    * shell files as they are on the classpath, so every deploy that changes one is a new service
    * worker, installed into its own cache, and the same commit gives the same name everywhere.
    */
  lazy val cacheName: String = updates match
    case Updates.OnLaunch  => s"$folder-shell-v1"
    case Updates.WhenAsked => s"$folder-shell-$release"

  /** Where the app's pictures and fonts are kept between releases (see the service worker). */
  def mediaCacheName: String = s"$folder-media"

  private def release: String =
    val digest = java.security.MessageDigest.getInstance("SHA-256")
    shellFiles.foreach { path =>
      digest.update(path.getBytes("UTF-8"))
      digest.update(shellBytes(path).getOrElse(Array.emptyByteArray))
    }
    digest.digest().take(10).map(b => f"${b & 0xff}%02x").mkString

  /** A shell file's bytes as served: the page is index.html, the manifest is generated. */
  private def shellBytes(path: String): Option[Array[Byte]] = path match
    case "/"          => resourceBytes(folder, "index.html")
    case ManifestPath => Some(manifest.getBytes("UTF-8"))
    case LauncherIconPath => resourceBytes("launcher", "icon.svg")
    case PlatformCssPath => resourceBytes("platform", "platform.css")
    case other        => resourceBytes(folder, other.stripPrefix("/"))

  def serviceWorker: String =
    ServiceWorkerTemplate
      .replace("__CACHE__", cacheName)
      .replace("__SHELL__", shellFiles.map(_.toJson).mkString("[", ", ", "]"))
      .replace("__CACHE_FIRST__", (updates == Updates.WhenAsked).toString)
      .replace("__MEDIA__", mediaCacheName)
      .replace("__SERVER_PAGES__", serverPages.map(_.toJson).mkString("[", ", ", "]")) +
      push.fold("")(notice => s"""
        |self.addEventListener('push', event => {
        |  event.waitUntil(self.registration.showNotification(${shortName.toJson}, {
        |    body: ${notice.body.toJson}, icon: '/icons/icon-192.png', tag: ${notice.tag.toJson},
        |    data: { url: ${notice.url.toJson} }
        |  }))
        |})
        |""".stripMargin)

  /** The manifest, service worker, icons, and the app's `client.js` and `app.css`. Mount them
    * alongside the app's own routes, which add `/` and any other page paths (`page`).
    */
  def routes: Routes[Any, Response] = launcherIcon ++ Routes(
    Method.GET / "client.js" -> handler(resource("client.js", MediaType.application.javascript)),
    Method.GET / "app.css"   -> handler(resource("app.css", MediaType.text.css)),
    Method.GET / "manifest.webmanifest" -> handler(
      Response(body = Body.fromString(manifest), headers = Headers(Header.ContentType(MediaType("application", "manifest+json"))))
    ),
    // Never cached by the browser, so a new version is picked up on the next launch.
    Method.GET / "sw.js" -> handler(
      Response(body = Body.fromString(serviceWorker), headers = Headers(Header.ContentType(MediaType.application.javascript), Header.CacheControl.NoCache))
    ),
    Method.GET / "icon.svg" -> handler(resource("icon.svg", MediaType.image.`svg+xml`)),
    // Styles every app shares (platform/pwa's resources): load before the app's own stylesheet.
    Method.GET / "platform.css" -> handler(WebApp.resource("platform", "platform.css", MediaType.text.css)),
    Method.GET / "icons" / string("file") -> handler((file: String, _: Request) =>
      if file.matches("""[a-z0-9-]+\.png""") then resource(s"icons/$file", MediaType.image.png) else Response.status(Status.NotFound)
    ),
  )

object WebApp:
  val ManifestPath = "/manifest.webmanifest"
  /** The stylesheet every app shares (tokens, app bar, buttons, inputs, cards). */
  val PlatformCssPath = "/platform.css"
  val LauncherIconPath = "/all-apps.svg"
  private[pwa] val launcherIcon: Routes[Any, Response] =
    Routes(Method.GET / "all-apps.svg" -> handler(resource("launcher", "icon.svg", MediaType.image.`svg+xml`)))
  val SharePath    = "/share"

  /** A push's notification: the app's short name as the title, `body` under it, and a tap opens
    * `url` (focusing an open window). A newer one with the same `tag` replaces it.
    */
  final case class PushNotice(body: String, url: String = "/", tag: String = "push")

  /** One of the Home Screen icon's long-press actions: `name` is shown, `url` (the app's own, e.g.
    * "/?add=1") is opened. With no `icon` (a path in the app's folder, PNG or SVG) the app's
    * own icon is used.
    */
  final case class Shortcut(name: String, url: String, shortName: Option[String] = None, icon: Option[String] = None):
    private[pwa] def json: Json =
      Json.Obj(Chunk("name" -> Json.Str(name), "url" -> Json.Str(url)) ++
        Chunk.fromIterable(shortName.map(n => "short_name" -> Json.Str(n))) ++
        Chunk.fromIterable(icon.map(src =>
          "icons" -> Json.Arr(Json.Obj(
            "src"   -> Json.Str(src),
            "sizes" -> Json.Str(if src.endsWith(".svg") then "any" else "192x192"),
            "type"  -> Json.Str(contentType(src).fullType),
          ))
        )))

  /** How a new version of the app reaches people who already have it. */
  enum Updates:
    /** Pages and files come from the network when it answers within a few seconds, so everyone
      * gets each new version on their next launch, and from the saved copy otherwise. For a page
      * the server draws per person (the launcher), where a saved release would be stale.
      */
    case OnLaunch

    /** The default. Each release is downloaded whole into its own cache and served from there:
      * the app opens instantly and is the same with or without a signal, and a half-finished
      * download never touches the release in use. A new release waits until the person taps
      * "Update app" (`Pwa.Offline` in platform/client), or until every window of the app is
      * closed, so for a while an older page may talk to a newer API: keep API changes
      * backward-compatible across a release.
      */
    case WhenAsked

  private def icon(src: String, sizes: String, purpose: Option[String] = None): Json =
    Json.Obj(Chunk("src" -> Json.Str(src), "sizes" -> Json.Str(sizes), "type" -> Json.Str("image/png")) ++
      Chunk.fromIterable(purpose.map(p => "purpose" -> Json.Str(p))))

  /** A file from `resources/<folder>/`, or 404 if there's none. */
  /** The type of a file served from an app's folder, by its extension. */
  def contentType(path: String): MediaType =
    path.substring(path.lastIndexOf('.') + 1).toLowerCase match
      case "html"         => MediaType.text.html
      case "js" | "mjs"   => MediaType.application.javascript
      case "map" | "json" => MediaType.application.json
      case "css"          => MediaType.text.css
      case "webmanifest"  => MediaType("application", "manifest+json")
      case "ico"          => MediaType.image.`x-icon`
      case "png"          => MediaType.image.png
      case "jpg" | "jpeg" => MediaType.image.jpeg
      case "svg"          => MediaType.image.`svg+xml`
      case "txt"          => MediaType.text.plain
      case _              => MediaType.application.`octet-stream`

  def resource(folder: String, path: String, contentType: MediaType, extra: Header*): Response =
    resourceBytes(folder, path) match
      case Some(bytes) => Response(body = Body.fromArray(bytes), headers = Headers(Header.ContentType(contentType) +: extra))
      case None        => Response.text("Not found").status(Status.NotFound)

  private def resourceBytes(folder: String, path: String): Option[Array[Byte]] =
    Option(getClass.getClassLoader.getResourceAsStream(s"$folder/$path")).map(in => try in.readAllBytes() finally in.close())

  // OnLaunch (CACHE_FIRST false): pages and the app's own files come from the network when it
  // answers within a few seconds, and from the saved copy otherwise; a new worker takes over at
  // once. WhenAsked (CACHE_FIRST true): the release's own cache answers first, and a new worker
  // waits for the page's ACTIVATE_UPDATE. Either way the page can ask OFFLINE_STATUS whether every
  // shell file is saved. Data is the app's business (most keep it in localStorage), so the API is
  // never cached here.
  private val ServiceWorkerTemplate =
    """// Generated by platform/pwa (WebApp.scala): the app opens with no signal.
      |const CACHE = '__CACHE__'
      |const SHELL = __SHELL__
      |const CACHE_FIRST = __CACHE_FIRST__
      |const PATIENCE_MS = 3500
      |// Pictures and fonts, kept across releases: shown from here at once, refreshed behind.
      |const MEDIA = '__MEDIA__'
      |const MEDIA_MAX = 300
      |const SERVER_PAGES = __SERVER_PAGES__
      |
      |self.addEventListener('install', (event) => {
      |  // Past the browser's HTTP cache, so the saved copy is the one on the server now.
      |  const fresh = SHELL.map((path) => new Request(path, { cache: 'reload' }))
      |  const saved = caches.open(CACHE).then((cache) => cache.addAll(fresh))
      |  // A release that waits to be asked for doesn't take over until then.
      |  event.waitUntil(CACHE_FIRST ? saved : saved.then(() => self.skipWaiting()))
      |})
      |
      |self.addEventListener('activate', (event) => {
      |  event.waitUntil(
      |    caches.keys()
      |      .then((keys) => Promise.all(keys.filter((key) => key !== CACHE && key !== MEDIA).map((key) => caches.delete(key))))
      |      .then(() => self.clients.claim()),
      |  )
      |})
      |
      |self.addEventListener('message', (event) => {
      |  // SKIP_WAITING: what pages from before the shared worker ask (OpenSpaces' old one).
  if (event.data === 'ACTIVATE_UPDATE' || event.data === 'SKIP_WAITING') {
      |    self.skipWaiting()
      |  } else if (event.data === 'OFFLINE_STATUS') {
      |    // Whether every shell file is saved, so the page can say the app works offline.
      |    const port = event.ports[0]
      |    event.waitUntil(
      |      caches.open(CACHE)
      |        .then((cache) => Promise.all(SHELL.map((path) => cache.match(path))))
      |        .then((found) => port && port.postMessage({ ready: found.every(Boolean), cache: CACHE }))
      |        .catch(() => port && port.postMessage({ ready: false, cache: CACHE })),
      |    )
      |  }
      |})
      |
      |// A notification the app showed (Pwa.Notifications) was tapped: back to the app, at the
      |// notification's url if it has one.
      |self.addEventListener('notificationclick', (event) => {
      |  event.notification.close()
      |  const wanted = event.notification.data && event.notification.data.url
      |  const target = new URL(wanted || '/', self.location.origin)
      |  event.waitUntil((async () => {
      |    const windows = await self.clients.matchAll({ type: 'window', includeUncontrolled: true })
      |    const open = windows.find((w) => new URL(w.url).origin === self.location.origin)
      |    if (!open) return self.clients.openWindow(target.href)
      |    const focused = await open.focus()
      |    if (wanted && open.url !== target.href && 'navigate' in focused) await focused.navigate(target.href)
      |  })())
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
      |function isMedia(request, url) {
      |  return request.destination === 'image' || request.destination === 'font' ||
      |    /\.(png|jpe?g|gif|webp|svg|ico|woff2?)$/i.test(url.pathname)
      |}
      |
      |// The saved picture at once when there is one, a fresh copy fetched behind it for next time.
      |async function fromMedia(event, request) {
      |  const cache = await caches.open(MEDIA)
      |  const saved = await cache.match(request)
      |  const fresh = fetch(request).then(async (response) => {
      |    if (response.ok && response.type === 'basic' && !response.redirected) {
      |      await cache.put(request, response.clone())
      |      const keys = await cache.keys()
      |      // Oldest out first, so the pictures kept can't grow without end.
      |      await Promise.all(keys.slice(0, Math.max(0, keys.length - MEDIA_MAX)).map((key) => cache.delete(key)))
      |    }
      |    return response
      |  })
      |  if (saved) {
      |    event.waitUntil(fresh.catch(() => undefined))
      |    return saved
      |  }
      |  return fresh
      |}
      |
      |async function fromCache(request) {
      |  const cache = await caches.open(CACHE)
      |  return cache.match(shellKey(request))
      |}
      |
      |self.addEventListener('fetch', (event) => {
      |  const request = event.request
      |  const url = new URL(request.url)
      |  if (request.method !== 'GET' || url.origin !== self.location.origin) return
      |  if (url.pathname.startsWith('/api/') || url.pathname.startsWith('/auth/') || url.pathname === '/sw.js') return
      |  // A page the server answers itself: a file (a PDF), or one the app names (an OAuth callback).
      |  const lastPart = url.pathname.split('/').pop()
      |  // /index.html is the page itself (WebApp.file), as / is.
      |  const serverPage = request.mode === 'navigate' && url.pathname !== '/' && url.pathname !== '/index.html' &&
      |    (lastPart.includes('.') || SERVER_PAGES.some((start) => url.pathname.startsWith(start)))
      |  if (serverPage) return
      |  const isShell = request.mode === 'navigate' || SHELL.includes(url.pathname) || url.pathname.startsWith('/icons/')
      |  if (!isShell) {
      |    if (isMedia(request, url)) event.respondWith(fromMedia(event, request))
      |    return
      |  }
      |
      |  if (CACHE_FIRST) {
      |    // This release's own copy; the network only for what it doesn't have yet.
      |    event.respondWith(fromCache(request).then((saved) => saved || fromNetwork(request)))
      |    return
      |  }
      |
      |  event.respondWith((async () => {
      |    const network = fromNetwork(request)
      |    const saved = await fromCache(request)
      |    if (!saved) return network
      |    // A slow signal waits only so long before the saved copy is used.
      |    const timeout = new Promise((resolve) => setTimeout(() => resolve(saved), PATIENCE_MS))
      |    return Promise.race([network.catch(() => saved), timeout])
      |  })())
      |})
      |""".stripMargin
