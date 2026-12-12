package com.billding.dance

import com.billding.platform.db.TestDatabase
import com.billding.platform.hosting.{Access, SignedInUser}
import zio.*
import zio.http.*
import zio.json.*
import com.billding.platform.testkit.Calls.call
import zio.test.*

object DanceApiSpec extends ZIOSpecDefault:
  private val routes = TestDatabase.pool(DanceApp.Schema).flatMap(Api.routes)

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
    test("anyone can watch; only grant holders and admins add, edit, remove and restore videos") {
      ZIO.scoped(routes.flatMap { r =>
        val form = VideoForm(Butte.Uprising, "https://youtu.be/dQw4w9WgXcQ?t=75", " Counts 1–32 ", "Watch the arms")
        for
          visitor <- call(r, Method.GET, "/api/videos", None)
          anon    <- call(r, Method.POST, "/api/videos", None, form.toJson)
          dancer  <- call(r, Method.POST, "/api/videos", ana, form.toJson)
          added   <- call(r, Method.POST, "/api/videos", ana, form.toJson, granted = true)
          v        = added._2.fromJson[Video].toOption.get
          seen    <- call(r, Method.GET, "/api/videos", ana)
          leader  <- call(r, Method.GET, "/api/videos", bill, granted = true)
          edited  <- call(r, Method.PUT, s"/api/videos/${v.id}", bill, form.copy(title = "Counts 33–64").toJson, admin = true)
          badLink <- call(r, Method.PUT, s"/api/videos/${v.id}", bill, form.copy(link = "https://vimeo.com/1").toJson, admin = true)
          gone    <- call(r, Method.PUT, "/api/videos/nope", bill, form.toJson, admin = true)
          noDel   <- call(r, Method.DELETE, s"/api/videos/${v.id}", ana)
          deleted <- call(r, Method.DELETE, s"/api/videos/${v.id}", ana, granted = true)
          after   <- call(r, Method.GET, "/api/videos", None)
          noUndo  <- call(r, Method.POST, s"/api/videos/${v.id}/restore", ana)
          undone  <- call(r, Method.POST, s"/api/videos/${v.id}/restore", ana, granted = true)
          back    <- call(r, Method.GET, "/api/videos", None)
          twice   <- call(r, Method.POST, s"/api/videos/${v.id}/restore", ana, granted = true)
        yield assertTrue(
          visitor._1 == Status.Ok, visitor._2.fromJson[VideoList] == Right(VideoList(Nil, canEdit = false)),
          anon._1 == Status.Unauthorized,
          dancer._1 == Status.Forbidden,
          added._1 == Status.Ok,
          v == Video(v.id, Butte.Uprising, "Counts 1–32", "dQw4w9WgXcQ", 75, "Watch the arms"),
          seen._2.fromJson[VideoList] == Right(VideoList(List(v), canEdit = false)),
          leader._2.fromJson[VideoList].toOption.get.canEdit,
          edited._1 == Status.Ok, edited._2.fromJson[Video].toOption.get.title == "Counts 33–64",
          badLink._1 == Status.BadRequest, badLink._2.contains("YouTube"),
          gone._1 == Status.NotFound,
          noDel._1 == Status.Forbidden,
          deleted._1 == Status.NoContent,
          after._2.fromJson[VideoList].toOption.get.videos.isEmpty,
          noUndo._1 == Status.Forbidden,
          undone._1 == Status.NoContent,
          back._2.fromJson[VideoList].toOption.get.videos.map(_.title) == List("Counts 33–64"),
          twice._1 == Status.NotFound,
        )
      })
    } @@ withDb,
  )
