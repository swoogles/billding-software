package com.billding.dance

import com.billding.platform.db.TestDatabase
import com.billding.platform.hosting.{Access, SignedInUser}
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

object DanceApiSpec extends ZIOSpecDefault:
  private def call(routes: Routes[Any, Response], method: Method, path: String, as: Option[String], body: String = "") =
    val base = Request(method = method, url = URL.decode(path).toOption.get, body = Body.fromString(body))
    ZIO.scoped(routes.runZIO(as.fold(base)(SignedInUser.claim(base, _, None))).flatMap(r => r.body.asString.map(r.status -> _)))

  private val routes = TestDatabase.pool(DanceApp.Schema).map(ds => Api(PeopleStore(ds)).routes)

  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  private val ana  = Some("ana@example.com")
  private val bill = Some("bill@example.com")

  def spec = suite("Dance")(
    test("anyone signed in, at dance.<domain>") {
      assertTrue(DanceApp.access == Access.SignedIn, DanceApp.subdomain == "dance")
    },
    test("someone new hasn't chosen; their picks save, come back, and are theirs alone") {
      ZIO.scoped(routes.flatMap { r =>
        val picks = Prefs(Set(Butte.Uprising, Butte.Disco), own = List(OwnTodo("1", "  Buy skates ", done = false)))
        for
          before <- call(r, Method.GET, "/api/me", ana)
          saved  <- call(r, Method.PUT, "/api/me", ana, picks.toJson)
          after  <- call(r, Method.GET, "/api/me", ana)
          other  <- call(r, Method.GET, "/api/me", bill)
        yield assertTrue(
          before._1 == Status.Ok,
          before._2.fromJson[Prefs].toOption.get.chosen == false,
          saved._1 == Status.Ok,
          after._2.fromJson[Prefs] == Right(picks.copy(own = List(OwnTodo("1", "Buy skates")), chosen = true)),
          other._2.fromJson[Prefs].toOption.get == Prefs(),
        )
      })
    } @@ withDb,
    test("a piece that doesn't exist, garbage, and no sign-in are refused") {
      ZIO.scoped(routes.flatMap { r =>
        for
          unknown <- call(r, Method.PUT, "/api/me", ana, Prefs(Set("ballet")).toJson)
          garbage <- call(r, Method.PUT, "/api/me", ana, "{nope")
          anon    <- call(r, Method.GET, "/api/me", None)
        yield assertTrue(
          unknown._1 == Status.BadRequest, unknown._2.contains("ballet"),
          garbage._1 == Status.BadRequest,
          anon._1 == Status.Unauthorized,
        )
      })
    } @@ withDb,
  )
