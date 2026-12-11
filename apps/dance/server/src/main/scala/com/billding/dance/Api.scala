package com.billding.dance

import com.billding.platform.hosting.Requests.*
import zio.*
import zio.http.*
import zio.json.*

/** The page, and each person's picks. The schedule itself is in the page (Butte), not stored. */
final class Api(store: PeopleStore):
  import DanceApp.web

  private def mine(request: Request) =
    for
      who    <- me(request)
      stored <- store.get(who)
      prefs  <- stored match
                  case None => ZIO.succeed(Prefs())
                  case Some(json) =>
                    ZIO.fromEither(json.fromJson[Prefs]).mapError(e => IllegalStateException(s"stored prefs don't read: $e"))
    yield ok(prefs)

  private def save(request: Request) =
    for
      who   <- me(request)
      in    <- body[Prefs](request, Api.MaxBody)
      clean  = in.copy(own = in.own.map(t => t.copy(text = t.text.trim)), chosen = true)
      _     <- Prefs.problems(clean) match
                 case Nil => ZIO.unit
                 case ps  => refuse(Status.BadRequest, ps.take(3).mkString("; "))
      _     <- store.put(who, clean.toJson)
    yield ok(clean)

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""            -> handler(web.page),
    Method.GET / "api" / "me"  -> handler((r: Request) => handle("dance-me")(mine(r))),
    Method.PUT / "api" / "me"  -> handler((r: Request) => handle("dance-save")(save(r))),
  ) ++ web.routes

object Api:
  val MaxBody: Int = 64 * 1024
