package com.billding.cbbus

import zio.*
import zio.http.*
import zio.test.*
import com.billding.platform.pwa.WebApp

object CbBusAppSpec extends ZIOSpecDefault:

  private def get(path: String) = CbBusApp.web.file(Path.decode(path))

  def spec = suite("CbBusApp")(
    test("every page path is the app; files are themselves") {
      for
        root   <- get("/").body.asString
        shared <- get("/trip/somewhere").body.asString
      yield assertTrue(
        root.contains("compiledJavascript/main.js"),
        shared == root,
        get("/").headers.get(Header.CacheControl).isDefined,
        get("/styling/style.css").status == Status.Ok,
        get("/styling/style.css").headers.get(Header.ContentType).exists(_.mediaType == MediaType.text.css),
      )
    },
    test("the bundle the build adds is served") {
      assertTrue(get("/compiledJavascript/main.js").status == Status.Ok)
    },
    test("platform/pwa serves the worker and manifest ahead of the files, keeping every release whole") {
      for
        routes   <- CbBusApp.routes(com.billding.platform.hosting.AppContext("http://127.0.0.1"))
        fetch     = (p: String) => routes.runZIO(Request.get(URL.decode(p).toOption.get))
        sw       <- fetch("/sw.js")
        swBody   <- sw.body.asString
        manifest <- fetch("/manifest.webmanifest").flatMap(_.body.asString)
        icon     <- fetch("/icons/icon-192.png")
        page     <- fetch("/some/trip")
      yield assertTrue(
        sw.headers.get(Header.CacheControl).isDefined,
        swBody.contains("const CACHE_FIRST = true"),
        swBody.contains("\"/compiledJavascript/main.js\""),
        swBody.contains("\"/styling/style.css\""),
        manifest.contains("\"orientation\" : \"portrait\""),
        icon.status == Status.Ok,
        page.status == Status.Ok,
      )
    },
    test("every file the worker saves is one the server has") {
      assertTrue(CbBusApp.web.shellFiles.filterNot(_ == "/").filterNot(_ == WebApp.ManifestPath).filterNot(_ == WebApp.PlatformCssPath).filterNot(_ == WebApp.LauncherIconPath).forall(p => get(p).status == Status.Ok))
    },
    test("a missing file is a 404, and nothing outside the app's folder is reachable") {
      assertTrue(
        get("/styling/nope.css").status == Status.NotFound,
        get("/../feasts/index.html").status == Status.NotFound,
        get("/%2e%2e/feasts/index.html").status == Status.NotFound,
      )
    },
  )
