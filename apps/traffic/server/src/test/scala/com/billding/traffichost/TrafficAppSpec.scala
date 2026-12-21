package com.billding.traffichost

import com.billding.platform.hosting.AppContext
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*
import zio.test.*

object TrafficAppSpec extends ZIOSpecDefault:

  private def get(path: String) = TrafficApp.web.file(Path.decode(path))

  def spec = suite("TrafficApp")(
    test("the page loads the bundle, and every page path is the page") {
      for
        root  <- get("/").body.asString
        other <- get("/anything").body.asString
      yield assertTrue(
        root.contains("""src="/client.js""""),
        root.contains("""id="offline-status""""),
        other == root,
        get("/").headers.get(Header.CacheControl).isDefined,
      )
    },
    test("the bundle the build adds is served as JavaScript") {
      val bundle = get("/client.js")
      assertTrue(
        bundle.status == Status.Ok,
        bundle.headers.get(Header.ContentType).exists(_.mediaType == MediaType.application.javascript),
      )
    },
    test("every file the worker saves is one the server has") {
      assertTrue(TrafficApp.web.shellFiles.filterNot(_ == "/").filterNot(_ == WebApp.ManifestPath).filterNot(_ == WebApp.PlatformCssPath).filterNot(_ == WebApp.LauncherIconPath).forall(p => get(p).status == Status.Ok))
    },
    test("platform/pwa's worker keeps each release whole (WhenAsked) and lists the bundle") {
      for
        routes   <- TrafficApp.routes(AppContext("http://127.0.0.1"))
        fetch     = (p: String) => routes.runZIO(Request.get(URL.decode(p).toOption.get))
        sw       <- fetch("/sw.js").flatMap(_.body.asString)
        manifest <- fetch("/manifest.webmanifest").flatMap(_.body.asString)
        icon     <- fetch("/icons/icon-192.png")
      yield assertTrue(
        sw.contains("const CACHE_FIRST = true"),
        sw.contains("\"/client.js\""),
        manifest.contains("Embouteillage"),
        icon.status == Status.Ok,
      )
    },
    test("missing files are 404s, and nothing outside the app's folder is reachable") {
      assertTrue(
        get("/css/nope.css").status == Status.NotFound,
        get("/../cbbus/index.html").status == Status.NotFound,
        get("/%2e%2e/cbbus/index.html").status == Status.NotFound,
        get("/secret.txt").status == Status.NotFound,
      )
    },
  )
