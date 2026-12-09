package com.billding.cbbus

import zio.*
import zio.http.*
import zio.test.*

object CbBusAppSpec extends ZIOSpecDefault:

  private def get(path: String) = CbBusApp.serve(Path.decode(path))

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
    test("the bundles the build adds are served, the worker never from the HTTP cache") {
      assertTrue(
        get("/compiledJavascript/main.js").status == Status.Ok,
        get("/sw.js").status == Status.Ok,
        get("/sw.js").headers.get(Header.CacheControl).isDefined,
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
