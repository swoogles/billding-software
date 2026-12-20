package com.billding.cbbus

import zio.*
import zio.http.*
import zio.test.*
import com.billding.platform.pwa.WebApp

object CbBusAppSpec extends ZIOSpecDefault:

  private def get(path: String) = CbBusApp.web.file(Path.decode(path))

  def spec = suite("CbBusApp")(
    test("all directional GTFS platforms map to the app, including the two sides of Almont") {
      import crestedbutte.*
      val ids = Location.values.toList.flatMap(l => List(true, false).map(s => RtaStops.point(l, s).id)).toSet
      val ctx = com.billding.platform.hosting.AppTool.Context("https://bus.example", _ => ZIO.fail("unexpected call"))
      def run(to: String) = CbBusTools.all.head.run(ctx, Map("from" -> "38.665671,-106.845829", "to" -> to))
      for
        north <- run("CBMR")
        south <- run("library")
      yield assertTrue(ids.size == 25, north.contains("almont_out"), south.contains("almont_in"),
        north.contains("fromStraightLineMeters"), south.contains("GunnLib"))
    },
    test("next bus links decode into the actual scheduled plan, including the next service day") {
      import crestedbutte.*
      import zio.json.*
      val time = java.time.ZonedDateTime.parse("2026-12-16T05:21:00-07:00[America/Denver]")
      def result(now: java.time.ZonedDateTime) =
        CbBusTools.next(Location.RecCenter, Location.MountaineerSquare, now, "https://bus.example")
          .flatMap(_.fromJson[Map[String, String]]).toOption.get
      val trip = result(time)
      val segment = UrlEncoding.decodePlan(trip("plan")).toOption.get.routeSegments.head
      val night = CbBusTools.next(Location.MountaineerSquare, Location.RecCenter, time.withHour(23), "https://bus.example")
      assertTrue(trip("planUrl") == s"https://bus.example/?plan=${trip("plan")}&add=1", trip("departure").startsWith("2026-12-16 05:51"), segment.start.l == Location.RecCenter,
        segment.end.l == Location.MountaineerSquare, segment.end.t.toString == "06:57 AM",
        result(time.withHour(23))("departure").startsWith("2026-12-17 05:21"),
        night.exists(_.contains("2026-12-17 12:16 AM")), CbBusTools.next(Location.Almont, Location.Almont, time, "").isLeft)
    },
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
    test("the next_bus view names its script and stylesheets absolutely") {
      // Some hosts (Claude on Android) block <base>; relative URLs then resolve against the
      // sandbox's origin and the view is a blank box.
      val html = CbBusApp.agentViews.find(_.name == "next-bus").map(_.html("https://bus.example")).getOrElse("")
      val assets = "(?:src|href)=\"([^\"]+)\"".r.findAllMatchIn(html).map(_.group(1)).toList
      assertTrue(
        html.contains("<script src=\"https://bus.example/agentview.js\"></script>"),
        html.contains("href=\"https://bus.example/styling/style.css\""),
        html.contains("data-app-url=\"https://bus.example\""),
        assets.size >= 4,
        assets.forall(_.startsWith("https://bus.example/")),
      )
    },
    test("a missing file is a 404, and nothing outside the app's folder is reachable") {
      assertTrue(
        get("/styling/nope.css").status == Status.NotFound,
        get("/../feasts/index.html").status == Status.NotFound,
        get("/%2e%2e/feasts/index.html").status == Status.NotFound,
      )
    },
  )
