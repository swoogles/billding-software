package com.billding.platform.hosting

import zio.*
import zio.http.*
import zio.json.*

import java.util.UUID
import scala.util.Try

/** Ends a request early with this response: `ZIO.fail(Refused(...))`, or [[Requests.refuse]].
  * [[Requests.handle]] answers with it; anything else that fails is logged and answered with a 500.
  */
final case class Refused(response: Response) extends Exception(null, null, false, false)

/** What every app's JSON API does with a request: who's asking, reading the body, refusing with a
  * reason, and turning failures into replies the client shows (`{"error": "..."}`, which
  * platform/client's `Http` reads) while logging the unexpected ones with their stage.
  *
  * {{{
  * import com.billding.platform.hosting.Requests.*
  *
  * Method.PUT / "api" / "me" -> handler((r: Request) => as("dance-save", r) { me =>
  *   for
  *     prefs <- body[Prefs](r)
  *     _     <- refuse(Status.BadRequest, "pick a piece").when(prefs.pieces.isEmpty)
  *     _     <- store.put(me, prefs)
  *   yield ok(prefs)
  * })
  * }}}
  */
object Requests:
  /** A body this big or bigger is refused before it's parsed. */
  val DefaultMaxBody: Int = 1_000_000

  /** `{"error": message}` with this status. */
  def error(status: Status, message: String): Response =
    Response.json(Map("error" -> message).toJson).status(status)

  /** The value as JSON, 200. */
  def ok[A: JsonEncoder](a: A): Response = Response.json(a.toJson)

  /** Stops the request here with `{"error": message}`. */
  def refuse(status: Status, message: String): IO[Refused, Nothing] = ZIO.fail(Refused(error(status, message)))

  /** Runs the request: a [[Refused]] is the answer; anything else is logged with `stage` (e.g.
    * "dance-save") and answered "Something went wrong. Try again." with a 500.
    */
  def handle[R](stage: String)(effect: ZIO[R, Throwable, Response]): URIO[R, Response] =
    effect.catchAllCause { cause =>
      cause.failureOption match
        case Some(Refused(response)) => ZIO.succeed(response)
        case _ =>
          (ZIO.logErrorCause(s"Request failed at $stage", cause) @@ ZIOAspect.annotated("stage", stage))
            .as(error(Status.InternalServerError, "Something went wrong. Try again."))
    }

  /** [[handle]], for the signed-in person (their email, one spelling per mailbox); a 401 with
    * `signIn` for anyone else. The gate keeps strangers out of members-only apps; this is for a
    * signed-in route of an app whose other pages are public, and defence in depth.
    */
  def as[R](stage: String, request: Request, signIn: String = "Sign in first.")(f: String => ZIO[R, Throwable, Response]): URIO[R, Response] =
    handle(stage)(SignedInUser.email(request).fold(refuse(Status.Unauthorized, signIn))(f))

  /** The signed-in person's email, or a 401. */
  def me(request: Request): IO[Refused, String] =
    ZIO.fromOption(SignedInUser.email(request)).orElse(refuse(Status.Unauthorized, "Sign in first."))

  /** The body read as `A`; a 400 if it isn't one, a 413 if it's over `maxBytes`. */
  def body[A: JsonDecoder](request: Request, maxBytes: Int = DefaultMaxBody): IO[Throwable, A] =
    for
      text <- request.body.asString.orElse(refuse(Status.BadRequest, "That request couldn't be read."))
      _    <- refuse(Status.RequestEntityTooLarge, "That's too much to send at once.").when(text.length >= maxBytes)
      a    <- ZIO.fromEither(text.fromJson[A]).orElse(refuse(Status.BadRequest, "That request didn't make sense."))
    yield a

  /** An id from the path; a 404 ("No such <what>.") if it isn't one. */
  def pathId(raw: String, what: String = "thing"): IO[Refused, UUID] =
    ZIO.fromOption(Try(UUID.fromString(raw)).toOption).orElse(refuse(Status.NotFound, s"No such $what."))
