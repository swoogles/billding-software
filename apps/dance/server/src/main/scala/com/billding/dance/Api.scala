package com.billding.dance

import com.billding.platform.db.UserDocs
import com.billding.platform.hosting.{ObjectStore, SignedInUser}
import zio.*
import zio.http.*

import javax.sql.DataSource

/** The page, each person's picks (a Prefs document, platform/db's UserDocs, in `people`), and the
  * teaching videos (Videos), to-dos (Todos) and rehearsal cues (CueSheets) each piece's leaders
  * (Leaders) post.
  * The schedule itself is in the page (Butte), not stored.
  */
object Api:
  val MaxBody: Int = 64 * 1024

  /** `bucket`: where uploaded videos go; without one, adding videos is refused. */
  def routes(ds: DataSource, bucket: Option[ObjectStore] = None, mixer: SongMixer = SongMixer(), moved: Boolean = false): Task[Routes[Any, Response]] =
    for
      docs <- UserDocs.open(ds, table = "people")
      lock <- Semaphore.make(1)
      videos = Videos(ds)
      // The Blood version's server makes the videos now (its dance_making), so nothing here starts one.
      storage = bucket.map(store => store -> VideoJobs(videos, Songs(ds), store, mixer, lock))
    yield
      val leaders = Leaders(ds)
      val page = if moved then movedPage else Routes(Method.GET / "" -> handler(DanceApp.web.page))
      val routes = page
        ++ CalendarFile.routes
        ++ UserDocs.routes(docs, Prefs(), stage = "dance", MaxBody)(check)
        ++ Videos.routes(videos, leaders, storage)
        ++ Todos.routes(Todos(ds), leaders)
        ++ CueSheets.routes(CueSheets(ds), Songs(ds), leaders)
        ++ StagePlans.routes(StagePlans(ds), CueSheets(ds), leaders)
        ++ Leaders.routes(leaders)
        ++ DanceApp.web.routes
      // Note who signs in, so the admin can pick leaders from a list.
      routes.transform(_.contramapZIO[Any, Response, Request](r =>
        // Old tabs would write a cue sheet without the medley's per-song beats.
        if moved && r.method == Method.PUT && r.url.path.encode.startsWith("/api/music/") then
          ZIO.fail(Response.text("Open https://dance.blood.billdingsoftware.com to edit the music.").status(Status.Gone))
        else SignedInUser.email(r).fold(ZIO.unit)(leaders.seen).as(r)))

  private[dance] val movedPage = Routes(Method.GET / "" -> handler((r: Request) =>
    Response.redirect(URL.decode("https://dance.blood.billdingsoftware.com/" + r.url.queryParams.encode).toOption.get)))

  /** Trim personal to-dos and preserve the piece prompt when only the checklist has changed. */
  private def check(in: Prefs): Either[List[String], Prefs] =
    val clean = in.copy(own = in.own.map(t => t.copy(text = t.text.trim)), chosen = !in.needsPiecePrompt)
    Prefs.problems(clean) match
      case Nil => Right(clean)
      case ps  => Left(ps)
