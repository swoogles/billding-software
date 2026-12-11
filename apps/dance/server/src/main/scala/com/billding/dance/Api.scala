package com.billding.dance

import com.billding.platform.hosting.{Emails, SignedInUser}
import zio.*
import zio.http.*
import zio.json.*

/** The page, and each person's picks. The schedule itself is in the page (Butte), not stored. */
final class Api(store: PeopleStore):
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

  private def mine(request: Request) =
    for
      me     <- email(request)
      stored <- store.get(me)
      prefs  <- stored match
                  case None => ZIO.succeed(Prefs())
                  case Some(json) =>
                    ZIO.fromEither(json.fromJson[Prefs]).mapError(e => IllegalStateException(s"stored prefs don't read: $e"))
    yield Response.json(prefs.toJson)

  private def save(request: Request) =
    for
      me    <- email(request)
      text  <- request.body.asString.orElse(refuse(Status.BadRequest, "unreadable request"))
      _     <- refuse(Status.RequestEntityTooLarge, "that's too much to save").when(text.length > Api.MaxBody)
      in    <- ZIO.fromEither(text.fromJson[Prefs]).mapError(e => Refused(Response.json(Map("error" -> s"that request isn't right: $e").toJson).status(Status.BadRequest)))
      clean  = in.copy(own = in.own.map(t => t.copy(text = t.text.trim)), chosen = true)
      _     <- Prefs.problems(clean) match
                 case Nil => ZIO.unit
                 case ps  => refuse(Status.BadRequest, ps.take(3).mkString("; "))
      _     <- store.put(me, clean.toJson)
    yield Response.json(clean.toJson)

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""            -> handler(web.page),
    Method.GET / "client.js"   -> handler(web.resource("client.js", MediaType.application.javascript)),
    Method.GET / "app.css"     -> handler(web.resource("app.css", MediaType.text.css)),
    Method.GET / "api" / "me"  -> handler((r: Request) => handle("dance-me")(mine(r))),
    Method.PUT / "api" / "me"  -> handler((r: Request) => handle("dance-save")(save(r))),
  ) ++ web.routes

object Api:
  val MaxBody: Int = 64 * 1024
