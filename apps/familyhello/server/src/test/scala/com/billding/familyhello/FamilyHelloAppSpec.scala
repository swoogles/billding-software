package com.billding.familyhello

import com.billding.platform.hosting.{AppContext, SignedInUser}
import zio.*
import zio.http.*
import zio.test.*

object FamilyHelloAppSpec extends ZIOSpecDefault:
  def spec = suite("FamilyHelloApp")(
    test("serves its page as real HTML, naming who is signed in") {
      for
        routes   <- FamilyHelloApp.routes(AppContext("http://hello.family.localhost:8080"))
        response <- routes.runZIO(Request.get(URL.root).addHeader(SignedInUser.HeaderName, "<wife>@example.com"))
        body     <- response.body.asString
      yield assertTrue(
        response.status == Status.Ok,
        response.headers.get(Header.ContentType).exists(_.mediaType == MediaType.text.html),
        body.startsWith("<!doctype html>"),
        body.contains("&lt;wife&gt;@example.com"),
      )
    }
  )
