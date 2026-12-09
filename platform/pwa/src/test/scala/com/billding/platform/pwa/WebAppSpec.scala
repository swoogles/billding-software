package com.billding.platform.pwa

import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

object WebAppSpec extends ZIOSpecDefault:
  private val app = WebApp("demo", "Demo App", "Demo", "For testing.", "#111111", "#222222", acceptsShares = true)

  private def get(path: String) = app.routes.runZIO(Request.get(URL.decode(path).toOption.get))

  def spec = suite("WebApp")(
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
        body.contains("""const SHELL = ["/", "/client.js", "/app.css", "/icon.svg", "/manifest.webmanifest"]"""),
        !body.contains("__"),
      )
    },
    test("only icon file names are served from icons/") {
      for
        bad <- get("/icons/..%2Fsecret.png")
        odd <- get("/icons/icon.txt")
      yield assertTrue(bad.status == Status.NotFound, odd.status == Status.NotFound)
    },
  )
