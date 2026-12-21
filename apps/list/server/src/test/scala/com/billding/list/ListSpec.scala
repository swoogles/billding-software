package com.billding.list

import com.billding.platform.db.TestDatabase
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

object ListSpec extends ZIOSpecDefault:
  private def call(routes: Routes[Any, Response], method: Method, path: String, as: Option[String], body: String = "") =
    val base = Request(method = method, url = URL.decode(path).toOption.get, body = Body.fromString(body))
    ZIO.scoped(routes.runZIO(as.fold(base)(SignedInUser.claim(base, _, None))).flatMap(r => r.body.asString.map(r.status -> _)))

  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  def spec = suite("List")(
    test("MCP exposes my saved items") {
      val reads = ListApp.agentReads
      val items = reads.head.source match
        case com.billding.platform.hosting.AppRead.Source.Get("/api/me", select) =>
          Notes(List("milk")).toJsonAST.toOption.flatMap(select).map(_.toJson)
        case _ => None
      assertTrue(reads.map(_.name) == List("my_notes"), items.contains("""["milk"]"""))
    },
    test("the page is the app's") {
      for body <- ListApp.web.page.body.asString
      yield assertTrue(body.contains("<title>List</title>"))
    },
    test("each person's notes save, come back, and are theirs alone") {
      ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap(ListApp.build).flatMap { r =>
        for
          saved <- call(r, Method.PUT, "/api/me", Some("ana@example.com"), Notes(List(" milk ", "")).toJson)
          back  <- call(r, Method.GET, "/api/me", Some("ana@example.com"))
          other <- call(r, Method.GET, "/api/me", Some("bill@example.com"))
          anon  <- call(r, Method.GET, "/api/me", None)
        yield assertTrue(
          saved._1 == Status.Ok,
          back._2.fromJson[Notes] == Right(Notes(List("milk"))),
          other._2.fromJson[Notes] == Right(Notes()),
          anon._1 == Status.Unauthorized,
        )
      })
    } @@ withDb,
  )
