package com.billding.dance

import com.billding.dance.Api.*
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

  private val routes = TestDatabase.pool(DanceApp.Schema).map(ds => Api(PieceStore(ds)).routes)

  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  private val ana  = Some("ana@example.com")
  private val bill = Some("bill@example.com")

  def spec = suite("Dance")(
    test("granted people only, at dance.<domain>") {
      assertTrue(DanceApp.access == Access.Members(Set.empty), DanceApp.subdomain == "dance")
    },
    test("a piece is created, listed, opened, and downloaded as the tools' piece.json") {
      ZIO.scoped(routes.flatMap { r =>
        for
          made     <- call(r, Method.POST, "/api/pieces", ana, SavePiece("Uprising", Piece.starter()).toJson)
          v         = made._2.fromJson[PieceView].toOption.get
          listed   <- call(r, Method.GET, "/api/pieces", bill)
          opened   <- call(r, Method.GET, s"/api/pieces/${v.id}", bill)
          download <- call(r, Method.GET, s"/api/pieces/${v.id}/piece.json", bill)
        yield assertTrue(
          made._1 == Status.Created,
          v.version == 1,
          v.updatedBy == "ana@example.com",
          listed._2.fromJson[List[PieceSummary]].toOption.get.map(s => (s.title, s.formations)) == List(("Uprising", 1)),
          opened._2.fromJson[PieceView].toOption.get.piece == Piece.starter(),
          download._1 == Status.Ok,
          download._2.fromJson[Piece] == Right(Piece.starter()),
          download._2.contains("\"X\""),
        )
      })
    } @@ withDb,
    test("a save over an old version is refused, naming who saved since") {
      ZIO.scoped(routes.flatMap { r =>
        for
          made   <- call(r, Method.POST, "/api/pieces", ana, SavePiece("Uprising", Piece.starter()).toJson)
          v       = made._2.fromJson[PieceView].toOption.get
          moved   = v.piece.copy(formations = v.piece.formations :+ v.piece.formations.head.copy(name = "Two"))
          first  <- call(r, Method.PUT, s"/api/pieces/${v.id}", bill, SavePiece("Uprising", moved, Some(1)).toJson)
          stale  <- call(r, Method.PUT, s"/api/pieces/${v.id}", ana, SavePiece("Uprising", v.piece, Some(1)).toJson)
          noBase <- call(r, Method.PUT, s"/api/pieces/${v.id}", ana, SavePiece("Uprising", v.piece).toJson)
        yield assertTrue(
          first._1 == Status.Ok,
          first._2.fromJson[PieceView].toOption.get.version == 2,
          stale._1 == Status.Conflict,
          stale._2.contains("bill saved this piece"),
          noBase._1 == Status.BadRequest,
        )
      })
    } @@ withDb,
    test("a broken piece is refused with what's wrong; deleting hides it") {
      ZIO.scoped(routes.flatMap { r =>
        val p   = Piece.starter()
        val bad = p.copy(formations = List(p.formations.head.copy(X = Nil)))
        for
          refused  <- call(r, Method.POST, "/api/pieces", ana, SavePiece("Uprising", bad).toJson)
          untitled <- call(r, Method.POST, "/api/pieces", ana, SavePiece("  ", p).toJson)
          garbage  <- call(r, Method.POST, "/api/pieces", ana, "{not json")
          anon     <- call(r, Method.POST, "/api/pieces", None, SavePiece("Uprising", p).toJson)
          made     <- call(r, Method.POST, "/api/pieces", ana, SavePiece("Gone soon", p).toJson)
          id        = made._2.fromJson[PieceView].toOption.get.id
          deleted  <- call(r, Method.DELETE, s"/api/pieces/$id", bill)
          after    <- call(r, Method.GET, s"/api/pieces/$id", bill)
          bogus    <- call(r, Method.GET, "/api/pieces/not-an-id", bill)
        yield assertTrue(
          refused._1 == Status.BadRequest,
          refused._2.contains("team X has 12 dancers but 0 spots"),
          untitled._2.contains("needs a title"),
          garbage._1 == Status.BadRequest,
          anon._1 == Status.Unauthorized,
          deleted._1 == Status.Ok,
          after._1 == Status.NotFound,
          bogus._1 == Status.NotFound,
        )
      })
    } @@ withDb,
    test("download names: safe file names from titles") {
      assertTrue(fileName("Uprising v2") == "Uprising v2", fileName("a/b\"c") == "abc", fileName("///") == "piece")
    },
  ) @@ TestAspect.sequential
