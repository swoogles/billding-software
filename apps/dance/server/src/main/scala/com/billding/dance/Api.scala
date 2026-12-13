package com.billding.dance

import com.billding.platform.db.UserDocs
import zio.*
import zio.http.*

import javax.sql.DataSource

/** The page, each person's picks (a Prefs document, platform/db's UserDocs, in `people`), and the
  * teaching videos (Videos), to-dos (Todos) and rehearsal cues (CueSheets) the leaders post.
  * The schedule itself is in the page (Butte), not stored.
  */
object Api:
  val MaxBody: Int = 64 * 1024

  def routes(ds: DataSource): Task[Routes[Any, Response]] =
    UserDocs.open(ds, table = "people").map(docs =>
      Routes(Method.GET / "" -> handler(DanceApp.web.page))
        ++ CalendarFile.routes
        ++ UserDocs.routes(docs, Prefs(), stage = "dance", MaxBody)(check)
        ++ Videos.routes(Videos(ds))
        ++ Todos.routes(Todos(ds))
        ++ CueSheets.routes(CueSheets(ds))
        ++ DanceApp.web.routes
    )

  /** Trim personal to-dos and preserve the piece prompt when only the checklist has changed. */
  private def check(in: Prefs): Either[List[String], Prefs] =
    val clean = in.copy(own = in.own.map(t => t.copy(text = t.text.trim)), chosen = !in.needsPiecePrompt)
    Prefs.problems(clean) match
      case Nil => Right(clean)
      case ps  => Left(ps)
