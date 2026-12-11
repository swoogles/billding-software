package com.billding.dance

import com.billding.platform.db.UserDocs
import zio.*
import zio.http.*

import javax.sql.DataSource

/** The page, and each person's picks (a Prefs document, platform/db's UserDocs, in `people`).
  * The schedule itself is in the page (Butte), not stored.
  */
object Api:
  val MaxBody: Int = 64 * 1024

  def routes(ds: DataSource): Task[Routes[Any, Response]] =
    UserDocs.open(ds, table = "people").map(docs =>
      Routes(Method.GET / "" -> handler(DanceApp.web.page))
        ++ UserDocs.routes(docs, Prefs(), stage = "dance", MaxBody)(check)
        ++ DanceApp.web.routes
    )

  /** Own to-dos trimmed, `chosen` set once saved, and no pieces or to-dos that don't exist. */
  private def check(in: Prefs): Either[List[String], Prefs] =
    val clean = in.copy(own = in.own.map(t => t.copy(text = t.text.trim)), chosen = true)
    Prefs.problems(clean) match
      case Nil => Right(clean)
      case ps  => Left(ps)
