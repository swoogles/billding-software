package com.billding.dance

import com.billding.platform.hosting.{Emails, SignedInUser}
import zio.*
import zio.http.*
import zio.json.*

import java.util.UUID
import scala.util.Try

/** The page and its API. The gate has already checked the person may use the app; every piece is
  * shared by everyone who can.
  */
final class Api(store: PieceStore):
  import Api.*
  import DanceApp.web

  private final case class Refused(response: Response) extends Exception(null, null, false, false)

  private def refuse(status: Status, error: String) =
    ZIO.fail(Refused(Response.json(Map("error" -> error).toJson).status(status)))

  private def handle(stage: String)(effect: ZIO[Any, Throwable, Response]): UIO[Response] =
    effect.catchAll {
      case Refused(response) => ZIO.succeed(response)
      case e =>
        (ZIO.logErrorCause(s"Dance request failed: ${e.getMessage}", Cause.fail(e)) @@ ZIOAspect.annotated("stage", stage))
          .as(Response.json(Map("error" -> "something went wrong").toJson).status(Status.InternalServerError))
    }

  private def email(request: Request) =
    ZIO.fromOption(SignedInUser.email(request).map(Emails.canonical)).orElse(refuse(Status.Unauthorized, "not signed in"))

  private def uuid(raw: String) =
    ZIO.fromOption(Try(UUID.fromString(raw)).toOption).orElse(refuse(Status.NotFound, "no such piece"))

  private def body[A: JsonDecoder](request: Request) =
    for
      text <- request.body.asString.orElse(refuse(Status.BadRequest, "unreadable request"))
      _    <- refuse(Status.RequestEntityTooLarge, "that piece is too big to save").when(text.length > MaxBody)
      a    <- ZIO.fromEither(text.fromJson[A]).mapError(e => Refused(Response.json(Map("error" -> s"that request isn't right: $e").toJson).status(Status.BadRequest)))
    yield a

  private def checked(save: SavePiece) =
    val title = save.title.trim.replaceAll("""\s+""", " ")
    val problems =
      (if title.isEmpty then List("the piece needs a title") else if title.length > Piece.MaxTitle then List(s"a title is at most ${Piece.MaxTitle} characters") else Nil) ++
        Piece.problems(save.piece)
    if problems.nonEmpty then refuse(Status.BadRequest, problems.take(3).mkString("; "))
    else ZIO.succeed((title, save.piece.toJson))

  private def view(p: StoredPiece) =
    ZIO.fromEither(p.body.fromJson[Piece]).mapError(e => IllegalStateException(s"stored piece ${p.id} doesn't read: $e"))
      .map(piece => PieceView(p.id.toString, p.title, p.version, p.updatedAt.toString, p.updatedBy, piece))

  private def summary(p: StoredPiece) =
    val formations = p.body.fromJson[Piece].map(_.formations.size).getOrElse(0)
    PieceSummary(p.id.toString, p.title, p.version, p.updatedAt.toString, p.updatedBy, formations)

  private def list =
    store.all.map(ps => Response.json(ps.map(summary).toJson))

  private def get(raw: String) =
    for
      id <- uuid(raw)
      p  <- store.get(id).someOrElseZIO(refuse(Status.NotFound, "no such piece"))
      v  <- view(p)
    yield Response.json(v.toJson)

  private def create(request: Request) =
    for
      me            <- email(request)
      in            <- body[SavePiece](request)
      (title, json) <- checked(in)
      id            <- ZIO.succeed(UUID.randomUUID())
      saved         <- store.create(id, title, json, me)
      _             <- ZIO.logInfo(s"Piece started: ${in.piece.formations.size} formations") @@ ZIOAspect.annotated("stage" -> "dance-create", "by" -> me)
      v             <- view(saved)
    yield Response.json(v.toJson).status(Status.Created)

  private def update(raw: String, request: Request) =
    for
      me            <- email(request)
      id            <- uuid(raw)
      in            <- body[SavePiece](request)
      base          <- ZIO.fromOption(in.base).orElse(refuse(Status.BadRequest, "a save must say which version it changes"))
      (title, json) <- checked(in)
      result        <- store.update(id, base, title, json, me).someOrElseZIO(refuse(Status.NotFound, "no such piece"))
      saved         <- result match
                         case Right(s) => ZIO.succeed(s)
                         case Left(current) =>
                           (ZIO.logInfo(s"Save refused: version $base is behind ${current.version}") @@
                             ZIOAspect.annotated("stage" -> "dance-conflict", "by" -> me)) *>
                             refuse(Status.Conflict, s"${current.updatedBy.takeWhile(_ != '@')} saved this piece since you opened it.")
      v             <- view(saved)
    yield Response.json(v.toJson)

  private def delete(raw: String, request: Request) =
    for
      me <- email(request)
      id <- uuid(raw)
      ok <- store.delete(id, me)
      _  <- refuse(Status.NotFound, "no such piece").unless(ok)
      _  <- ZIO.logInfo("Piece deleted") @@ ZIOAspect.annotated("stage" -> "dance-delete", "by" -> me, "piece" -> id.toString)
    yield Response.json("{}")

  /** The piece as the dance-formations tools' piece.json, as a download. */
  private def download(raw: String) =
    for
      id <- uuid(raw)
      p  <- store.get(id).someOrElseZIO(refuse(Status.NotFound, "no such piece"))
      v  <- view(p)
    yield Response(
      Status.Ok,
      Headers(
        Header.ContentType(MediaType.application.json),
        Header.Custom("Content-Disposition", s"""attachment; filename="${fileName(p.title)}.json""""),
      ),
      Body.fromString(v.piece.toJsonPretty),
    )

  private val page = handler(web.page)

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""                                           -> page,
    Method.GET / "piece" / string("id")                       -> handler((_: String, _: Request) => web.page),
    Method.GET / "client.js"                                  -> handler(web.resource("client.js", MediaType.application.javascript)),
    Method.GET / "app.css"                                    -> handler(web.resource("app.css", MediaType.text.css)),
    Method.GET / "api" / "pieces"                             -> handler((_: Request) => handle("dance-list")(list)),
    Method.POST / "api" / "pieces"                            -> handler((r: Request) => handle("dance-create")(create(r))),
    Method.GET / "api" / "pieces" / string("id")              -> handler((id: String, _: Request) => handle("dance-get")(get(id))),
    Method.PUT / "api" / "pieces" / string("id")              -> handler((id: String, r: Request) => handle("dance-update")(update(id, r))),
    Method.DELETE / "api" / "pieces" / string("id")           -> handler((id: String, r: Request) => handle("dance-delete")(delete(id, r))),
    Method.GET / "api" / "pieces" / string("id") / "piece.json" -> handler((id: String, _: Request) => handle("dance-download")(download(id))),
  ) ++ web.routes

object Api:
  val MaxBody: Int = 1024 * 1024

  final case class SavePiece(title: String, piece: Piece, base: Option[Int] = None) derives JsonCodec
  final case class PieceView(id: String, title: String, version: Int, updatedAt: String, updatedBy: String, piece: Piece) derives JsonCodec
  final case class PieceSummary(id: String, title: String, version: Int, updatedAt: String, updatedBy: String, formations: Int) derives JsonCodec

  /** A title as a safe file name: "Uprising v2" -> "Uprising v2". */
  def fileName(title: String): String =
    val clean = title.replaceAll("""[^\p{Alnum} ._-]""", "").trim
    if clean.isEmpty then "piece" else clean
