package com.billding.platform.pwa

import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

object WebAppSpec extends ZIOSpecDefault:
  private val app = WebApp("demo", "Demo App", "Demo", "For testing.", "#111111", "#222222", acceptsShares = true, updates = WebApp.Updates.OnLaunch)

  private def get(path: String) = app.routes.runZIO(Request.get(URL.decode(path).toOption.get))

  def spec = suite("WebApp")(
    test("a push shows only the app's fixed wording and opens its url; without a notice pushes are ignored") {
      val noticed = app.copy(push = Some(WebApp.PushNotice("Have a moment?", url = "/#daily", tag = "daily"))).serviceWorker
      assertTrue(
        noticed.contains("addEventListener('push'"),
        noticed.contains("body: \"Have a moment?\""), noticed.contains("tag: \"daily\""), noticed.contains("url: \"/#daily\""),
        !noticed.substring(noticed.indexOf("addEventListener('push'")).contains("event.data"),
        !app.serviceWorker.contains("addEventListener('push'"),
      )
    },
    test("the manifest says what the app is, with its icons and share target") {
      for
        response <- get("/manifest.webmanifest")
        body     <- response.body.asString
        json      = body.fromJson[Json].toOption.get
        field     = (k: String) => json.asObject.flatMap(_.get(k))
      yield assertTrue(
        response.status == Status.Ok,
        response.header(Header.ContentType).exists(_.mediaType.fullType == "application/manifest+json"),
        field("name").contains(Json.Str("Demo App")),
        field("short_name").contains(Json.Str("Demo")),
        field("theme_color").contains(Json.Str("#111111")),
        field("icons").flatMap(_.asArray).exists(_.size == 3),
        field("share_target").isDefined,
      )
    },
    test("shortcuts are in the manifest only when the app has some, each with its name, url and icon") {
      val withShortcuts = app.copy(shortcuts = List(
        WebApp.Shortcut("Add to Groceries", "/?add=1", shortName = Some("Add")),
        WebApp.Shortcut("Start shopping", "/?shopping=1", icon = Some("/icons/icon-192.png")),
      ))
      val json      = withShortcuts.manifest.fromJson[Json].toOption.get
      val shortcuts = json.asObject.flatMap(_.get("shortcuts")).flatMap(_.asArray).getOrElse(Chunk.empty)
      def field(i: Int, k: String) = shortcuts.lift(i).flatMap(_.asObject).flatMap(_.get(k))
      val icon = field(1, "icons").flatMap(_.asArray).flatMap(_.headOption).flatMap(_.asObject)
      assertTrue(
        !app.manifest.contains("shortcuts"),
        shortcuts.size == 2,
        field(0, "name").contains(Json.Str("Add to Groceries")),
        field(0, "url").contains(Json.Str("/?add=1")),
        field(0, "short_name").contains(Json.Str("Add")),
        field(0, "icons").isEmpty,
        field(1, "url").contains(Json.Str("/?shopping=1")),
        icon.flatMap(_.get("src")).contains(Json.Str("/icons/icon-192.png")),
        icon.flatMap(_.get("type")).contains(Json.Str("image/png")),
      )
    },
    test("with no index.html of its own, the page is built from the app's facts") {
      for body <- app.page.body.asString
      yield assertTrue(
        body.contains("<title>Demo App</title>"),
        body.contains("""<meta name="theme-color" content="#111111">"""),
        body.contains("""content="Demo">"""),
        body.contains("""<div id="root">"""),
        body.contains("""src="/client.js""""),
        body.indexOf("/platform.css") < body.indexOf("/app.css"),
      )
    },
    test("no share target unless the app takes shares") {
      assertTrue(!app.copy(acceptsShares = false).manifest.contains("share_target"))
    },
    test("the service worker keeps the app's shell under its own cache, and is never cached") {
      for
        response <- get("/sw.js")
        body     <- response.body.asString
      yield assertTrue(
        response.header(Header.CacheControl).isDefined,
        body.contains("const CACHE = 'demo-shell-v1'"),
        body.contains("""const SHELL = ["/", "/client.js", "/app.css", "/icon.svg", "/manifest.webmanifest", "/platform.css", "/all-apps.svg"]"""),
        !body.contains("__"),
      )
    },
    test("an OnLaunch app fetches the newest copy first and takes over at once") {
      val sw = app.serviceWorker
      assertTrue(sw.contains("const CACHE_FIRST = false"), sw.contains("self.skipWaiting()"))
    },
    test("by default each release is kept in a cache named for its files, served first") {
      assertTrue(WebApp("demo", "Demo App", "Demo", "For testing.", "#111111", "#222222").updates == WebApp.Updates.WhenAsked)
    },
    test("a WhenAsked app keeps each release in a cache named for its files, served first") {
      val released = app.copy(updates = WebApp.Updates.WhenAsked)
      val sw       = released.serviceWorker
      assertTrue(
        released.cacheName.matches("demo-shell-[0-9a-f]{20}"),
        sw.contains(s"const CACHE = '${released.cacheName}'"),
        sw.contains("const CACHE_FIRST = true"),
        sw.contains("'ACTIVATE_UPDATE'"),
        // The same files give the same release; anything in the shell changing gives a new one.
        released.cacheName == app.copy(updates = WebApp.Updates.WhenAsked).cacheName,
        released.cacheName != released.copy(name = "Renamed").cacheName,
        released.cacheName != released.copy(shell = List("/client.js")).cacheName,
      )
    },
    test("pictures and fonts are kept across releases; server pages and files are left to the server") {
      val sw = app.copy(serverPages = List("/slack/")).serviceWorker
      assertTrue(
        sw.contains("const MEDIA = 'demo-media'"),
        sw.contains("key !== CACHE && key !== MEDIA"),
        sw.contains("""const SERVER_PAGES = ["/slack/"]"""),
        sw.contains("lastPart.includes('.')"),
        sw.contains("'SKIP_WAITING'"),
        !sw.contains("__"),
      )
    },
    test("only icon file names are served from icons/") {
      for
        bad <- get("/icons/..%2Fsecret.png")
        odd <- get("/icons/icon.txt")
      yield assertTrue(bad.status == Status.NotFound, odd.status == Status.NotFound)
    },
  )
