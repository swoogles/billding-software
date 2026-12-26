package com.billding.dance

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.{Access, ObjectStore, SignedInUser}
import zio.*
import zio.http.*
import zio.json.*
import com.billding.platform.testkit.Calls.call
import zio.test.*

object DanceApiSpec extends ZIOSpecDefault:
  private val routes = TestDatabase.pool(DanceApp.Schema).flatMap(Api.routes(_))

  /** The routes (with no bucket), and the videos store under them, to put uploads in place. */
  private val withVideos = TestDatabase.pool(DanceApp.Schema).flatMap(ds => Api.routes(ds).map(_ -> Videos(ds)))

  /** An uploaded video, as if its upload arrived; `made` once VideoJobs has finished it. */
  private def uploaded(videos: Videos, id: String, piece: String = Butte.Uprising, made: Boolean = true) =
    videos.add(id, piece, s"Video $id", s"dance/videos/$id/original", "ana@example.com") *>
      videos.made(id, s"dance/videos/$id/video.mp4", s"dance/videos/$id/poster.jpg", 24_000_000, Some(12.5), "").when(made)

  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  private val ana  = Some("ana@example.com")
  private val bill = Some("bill@example.com")

  def spec = suite("Dance")(
    test("the old page sends shared links to Blood and refuses stale music edits") {
      ZIO.scoped {
        for
          ds <- TestDatabase.pool(DanceApp.Schema)
          app <- Api.routes(ds, moved = true)
          page <- app.runZIO(Request.get(URL.decode("/?piece=uprising").toOption.get))
          cue <- call(app, Method.PUT, "/api/music/uprising", bill, admin = true)
          song <- call(app, Method.PUT, "/api/music/uprising/song", bill, admin = true)
        yield assertTrue(
          page.header(Header.Location).map(_.url.encode).contains("https://dance.blood.billdingsoftware.com/?piece=uprising"),
          cue._1 == Status.Gone, song._1 == Status.Gone)
      }
    } @@ withDb,
    test("agent follows saved pieces, counts rehearsals and links to the player") {
      val ctx = com.billding.platform.hosting.AppTool.Context("https://dance.example", _ =>
        ZIO.succeed(Prefs(Set(Butte.Uprising)).toJson))
      def run(name: String, args: Map[String,String] = Map.empty) = DanceTools.all.find(_.name == name).get.run(ctx, args)
      val piece = Map("piece" -> "Uprising")
      for
        _ <- TestClock.setTime(java.time.Instant.parse("2026-12-16T19:00:00Z"))
        next <- run("next_rehearsal")
        count <- run("rehearsals_left", piece)
        showing <- run("next_showing")
        player <- run("practice_piece", piece)
        _ <- TestClock.setTime(java.time.Instant.parse("2027-02-26T19:00:00Z"))
        last <- run("next_showing")
      yield assertTrue(next.contains("2026-12-20"), next.contains("Gunnison Arts Center"),
        count == """{"remaining":6}""", showing.contains("First Showing"), last == "null",
        player.contains("?piece=uprising#music"))
    },
    test("the schedule is left for the Blood version, and a newer one takes its place") {
      ZIO.scoped(TestDatabase.pool(DanceApp.Schema).flatMap { ds =>
        def read = Sql(ds, "dance").connect("schedule-read") {
          sql"SELECT body::text FROM schedule".query[String].run().toList
        }
        for
          _     <- SharedSchedule.publish(ds, SharedSchedule.current.copy(updated = "2026-01-01", events = Nil))
          _     <- SharedSchedule.publish(ds)
          found <- read
        yield assertTrue(
          found.map(_.fromJson[SharedSchedule]) == List(Right(SharedSchedule.current)),
          SharedSchedule.current.events.size == Butte.events.size,
          // The Blood version reads the kind as a word, and the times as Mountain ones.
          found.head.contains("\"Rehearsal\""),
          Butte.events.forall(e => e.start.endsWith("T" + e.start.slice(11, 16) + ":00-07:00") && e.end.endsWith(":00-07:00")),
        )
      })
    } @@ withDb,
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
    test("saving to-dos keeps the piece prompt until the dancer chooses or skips") {
      ZIO.scoped(routes.flatMap { r =>
        val tasks = Prefs(done = Set("posted"), own = List(OwnTodo("1", "Buy skates", piece = Some(Butte.Disco))))
        for
          _       <- call(r, Method.PUT, "/api/me", ana, tasks.toJson)
          before  <- call(r, Method.GET, "/api/me", ana)
          _       <- call(r, Method.PUT, "/api/me", ana, tasks.copy(chosen = true).toJson)
          skipped <- call(r, Method.GET, "/api/me", ana)
        yield assertTrue(
          before._2.fromJson[Prefs] == Right(tasks),
          skipped._2.fromJson[Prefs] == Right(tasks.copy(chosen = true)),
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
    test("uploaded videos list in order, with the ones still being made; old YouTube ones stay hidden") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(DanceApp.Schema)
          videos  = Videos(ds)
          _      <- Sql(ds, "dance").connect("old-youtube") {
                      sql"INSERT INTO videos (id, piece, title, youtube, added_by) VALUES ('yt', 'uprising', 'Old', 'example0001', 'ana@example.com')"
                        .update.run()
                    }
          _      <- uploaded(videos, "earlier")
          _      <- Sql(ds, "dance").connect("age-clip") {
                      sql"UPDATE videos SET created_at = now() - interval '7 days' WHERE id = 'earlier'".update.run()
                    }
          _      <- uploaded(videos, "today", made = false)
          listed <- videos.all(leads = Set.empty)
          first   = listed.videos.head
        yield assertTrue(
          listed.videos.map(_.id) == List("earlier", "today"),
          listed.recentIds == Set("today"),
          first.songOffset == Some(12.5), first.size == 24_000_000L, first.version.nonEmpty, !first.processing,
          listed.videos(1).processing, listed.videos(1).version.isEmpty,
        )
      }
    } @@ withDb,
    test("anyone can watch; only leaders rename, remove and restore videos") {
      ZIO.scoped(withVideos.flatMap { (r, videos) =>
        val rename = VideoEdit(Butte.Uprising, "  Walk-on, counts  ")
        for
          _       <- uploaded(videos, "v1")
          visitor <- call(r, Method.GET, "/api/videos", None)
          dancer  <- call(r, Method.PUT, "/api/videos/v1", ana, rename.toJson)
          edited  <- call(r, Method.PUT, "/api/videos/v1", bill, rename.toJson, admin = true)
          blank   <- call(r, Method.PUT, "/api/videos/v1", bill, rename.copy(title = " ").toJson, admin = true)
          gone    <- call(r, Method.PUT, "/api/videos/nope", bill, rename.toJson, admin = true)
          noDel   <- call(r, Method.DELETE, "/api/videos/v1", ana)
          deleted <- call(r, Method.DELETE, "/api/videos/v1", ana, granted = true)
          after   <- call(r, Method.GET, "/api/videos", None)
          undone  <- call(r, Method.POST, "/api/videos/v1/restore", ana, granted = true)
          back    <- call(r, Method.GET, "/api/videos", None)
          twice   <- call(r, Method.POST, "/api/videos/v1/restore", ana, granted = true)
        yield assertTrue(
          visitor._1 == Status.Ok, visitor._2.fromJson[VideoList].toOption.get.videos.map(_.id) == List("v1"),
          dancer._1 == Status.Forbidden,
          edited._1 == Status.Ok, edited._2.fromJson[Video].toOption.get.title == "Walk-on, counts",
          blank._1 == Status.BadRequest,
          gone._1 == Status.NotFound,
          noDel._1 == Status.Forbidden,
          deleted._1 == Status.NoContent,
          after._2.fromJson[VideoList].toOption.get.videos.isEmpty,
          undone._1 == Status.NoContent,
          back._2.fromJson[VideoList].toOption.get.videos.map(_.title) == List("Walk-on, counts"),
          twice._1 == Status.NotFound,
        )
      })
    } @@ withDb,
    test("without a bucket, uploads are refused plainly; files are only for people signed in") {
      ZIO.scoped(withVideos.flatMap { (r, videos) =>
        val ask = UploadRequest(Butte.Uprising, 50_000_000)
        for
          _        <- uploaded(videos, "v1")
          dancer   <- call(r, Method.POST, "/api/videos/uploads", ana, ask.toJson)
          leader   <- call(r, Method.POST, "/api/videos/uploads", ana, ask.toJson, granted = true)
          visitor  <- call(r, Method.GET, "/api/videos/v1/file", None)
          signedIn <- call(r, Method.GET, "/api/videos/v1/file", ana)
        yield assertTrue(
          dancer._1 == Status.Forbidden,
          leader._1 == Status.ServiceUnavailable, leader._2.contains("isn't set up"),
          visitor._1 == Status.Unauthorized,
          signedIn._1 == Status.ServiceUnavailable,
        )
      })
    } @@ withDb,
    test("a video another app added is found and tried, once; one that's made is left alone") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(DanceApp.Schema)
          videos  = Videos(ds)
          lock   <- Semaphore.make(1)
          // A bucket that isn't there, so what's tried is marked failed.
          store   = ObjectStore(ObjectStore.Config("key", "secret", "https://bucket.invalid", "auto", "none"), "dance")
          jobs    = VideoJobs(videos, Songs(ds), store, SongMixer(), lock)
          _      <- uploaded(videos, "theirs", made = false)
          _      <- uploaded(videos, "done")
          found  <- videos.waiting
          _      <- jobs.look
          after  <- videos.waiting
          failed <- videos.get("theirs")
          done   <- videos.get("done")
          again  <- videos.isWaiting("theirs")
        yield assertTrue(
          found.map(_._1) == List("theirs"), after.isEmpty, !again,
          failed.exists(v => !v.processing && v.note.contains("went wrong")),
          done.exists(v => !v.processing && v.note.isEmpty),
        )
      }
    } @@ withDb,
    test("leaders reorder videos by trading neighbours; new ones go last") {
      ZIO.scoped(withVideos.flatMap { (r, videos) =>
        def order = call(r, Method.GET, "/api/videos", None).map(_._2.fromJson[VideoList].toOption.get.videos.map(_.id))
        def swap(a: String, b: String, granted: Boolean = true) =
          call(r, Method.POST, s"/api/videos/$a/swap/$b", ana, granted = granted).map(_._1)
        for
          _       <- ZIO.foreachDiscard(List("a", "b", "c"))(uploaded(videos, _))
          first   <- order
          up      <- swap("c", "b")
          second  <- order
          dancer  <- swap("a", "b", granted = false)
          missing <- swap("a", "nope")
          third   <- order
        yield assertTrue(
          first == List("a", "b", "c"),
          up == Status.NoContent,
          second == List("a", "c", "b"),
          dancer == Status.Forbidden,
          missing == Status.NotFound,
          third == second,
        )
      })
    } @@ withDb,
    test("a piece's leaders upload its song; only signed-in people can fetch it") {
      ZIO.scoped(routes.flatMap { r =>
        val path  = s"/api/music/${Butte.Disco}"
        val bytes = Array.tabulate[Byte](5000)(i => (i % 251).toByte)
        def put(as: Option[String], body: Array[Byte], name: String = "disco.mp3", kind: String = "audio/mpeg", granted: Boolean = false) =
          val req = Request(method = Method.PUT, url = URL.decode(s"$path/song").toOption.get, body = Body.fromArray(body))
            .addHeader("X-File-Name", name).addHeader("Content-Type", kind)
          val claimed = as.fold(req)(SignedInUser.claim(req, _, None, granted))
          ZIO.scoped(r.runZIO(claimed).flatMap(res => res.body.asString.map(res.status -> _)))
        def get(as: Option[String]) =
          val req = Request.get(URL.decode(s"$path/song").toOption.get)
          ZIO.scoped(r.runZIO(as.fold(req)(SignedInUser.claim(req, _, None))).flatMap(res => res.body.asArray.map(res.status -> _)))
        for
          none     <- get(ana)
          dancer   <- put(ana, bytes)
          notSong  <- put(bill, bytes, name = "notes.pdf", kind = "application/pdf", granted = true)
          tooBig   <- put(bill, Array.fill[Byte](SongInfo.MaxBytes + 1)(1), granted = true)
          uploaded <- put(bill, bytes, granted = true)
          sheet    <- call(r, Method.GET, path, None)
          anon     <- get(None)
          fetched  <- get(ana)
        yield
          val info = uploaded._2.fromJson[SongInfo].toOption.get
          assertTrue(
            none._1 == Status.NotFound,
            dancer._1 == Status.Forbidden,
            notSong._1 == Status.BadRequest,
            tooBig._1 == Status.BadRequest,
            info == SongInfo("disco.mp3", Songs.version(bytes), 5000),
            sheet._2.fromJson[MusicSheet].toOption.get.song.contains(info),
            anon._1 == Status.Unauthorized,
            fetched._1 == Status.Ok,
            fetched._2.sameElements(bytes),
          )
      })
    } @@ withDb,
    test("leaders make formations a section at a time; the stage map plays them in song order") {
      ZIO.scoped(routes.flatMap { r =>
        val p     = Butte.Disco
        val cues  = """{"cues":[{"id":"a","name":"Intro","at":0},{"id":"b","name":"Verse","at":10}],"bpm":120,"firstBeat":0,"leadIn":4}"""
        val start = """{"stage":{"half_width":7,"half_depth":5,"wing":2},"teams":{"X":[1],"O":[2]},
          |"sections":{"a":{"spots":{"1":[-1,0],"2":[1,0]},"counts":4}}}""".stripMargin
        val verse = """{"spots":{"1":[3,0],"2":[-3,0]},"counts":4}"""
        def read(x: (Status, String)) = x._2.fromJson[StageSheet].toOption.get
        for
          _        <- call(r, Method.PUT, s"/api/music/$p", bill, cues, granted = true)
          early    <- call(r, Method.PUT, s"/api/stage/$p/sections/b", bill, verse, granted = true)
          dancer   <- call(r, Method.PUT, s"/api/stage/$p/blocking", ana, start)
          started  <- call(r, Method.PUT, s"/api/stage/$p/blocking", bill, start, granted = true)
          offStage <- call(r, Method.PUT, s"/api/stage/$p/sections/b", bill, """{"spots":{"1":[0,40],"2":[0,0]},"counts":4}""", granted = true)
          missing  <- call(r, Method.PUT, s"/api/stage/$p/sections/b", bill, """{"spots":{"1":[0,0]},"counts":4}""", granted = true)
          saved    <- call(r, Method.PUT, s"/api/stage/$p/sections/b", bill, verse, granted = true)
          seen     <- call(r, Method.GET, s"/api/stage/$p", ana)
          cleared  <- call(r, Method.DELETE, s"/api/stage/$p/sections/b", bill, "", granted = true)
          badName  <- call(r, Method.PUT, s"/api/stage/$p/names", bill, """{"9":"Nobody"}""", granted = true)
          dName    <- call(r, Method.PUT, s"/api/stage/$p/names", ana, """{"1":"Sam"}""")
          named    <- call(r, Method.PUT, s"/api/stage/$p/names", bill, """{"1":" Sam ","2":""}""", granted = true)
        yield
          val plan = read(seen).plan.get
          assertTrue(
            early._1 == Status.Conflict,
            dancer._1 == Status.Forbidden,
            started._1 == Status.Ok, read(started).plan.map(_.formations.map(_.name)).contains(List("Intro")),
            offStage._1 == Status.BadRequest, offStage._2.contains("off the stage"),
            missing._1 == Status.BadRequest,
            saved._1 == Status.Ok,
            !read(seen).canEdit, plan.formations.map(_.name) == List("Intro", "Verse"),
            plan.at(11).spots("1") == (1.0, 0.0), // halfway through 4 counts at 120 bpm
            read(seen).blocking.map(_.sections.keySet).contains(Set("a", "b")),
            read(cleared).blocking.map(_.sections.keySet).contains(Set("a")),
            badName._1 == Status.BadRequest, dName._1 == Status.Forbidden,
            named._1 == Status.Ok, read(named).blocking.map(_.names).contains(Map("1" -> "Sam")),
            read(named).plan.flatMap(_.nameOf("1")).contains("Sam"),
            read(named).blocking.map(_.sections.keySet).contains(Set("a")),
          )
      })
    } @@ withDb,
    test("a piece's leaders upload its formations; signed-in dancers read them") {
      ZIO.scoped(routes.flatMap { r =>
        val path = s"/api/stage/${Butte.Uprising}"
        val file = """{"stage":{"half_width":7,"half_depth":5,"wing":2},"teams":{"X":[1],"O":[2]},"variant":null,
          |"formations":[{"name":"Open","hold":4,"transition":2,"dancers":{"1":[-1,0],"2":[1,0]}},
          |{"name":"Close","hold":4,"transition":0,"dancers":{"1":[0,1],"2":[0,-1]}}]}""".stripMargin
        for
          anon    <- call(r, Method.GET, path, None)
          before  <- call(r, Method.GET, path, ana)
          dancer  <- call(r, Method.PUT, path, ana, file)
          garbage <- call(r, Method.PUT, path, bill, """{"formations":"nope"}""", granted = true)
          saved   <- call(r, Method.PUT, path, bill, file, granted = true)
          after   <- call(r, Method.GET, path, ana)
          other   <- call(r, Method.GET, s"/api/stage/${Butte.Disco}", ana)
          sheet   <- call(r, Method.GET, "/stage-sheet.pdf", None)
        yield
          val read = after._2.fromJson[StageSheet].toOption.get
          assertTrue(
            anon._1 == Status.Unauthorized,
            before._2.fromJson[StageSheet].toOption.get == StageSheet(Butte.Uprising, None, canEdit = false, None),
            dancer._1 == Status.Forbidden,
            garbage._1 == Status.BadRequest, garbage._2.contains("piece.flat.numbered.json"),
            saved._1 == Status.Ok,
            !read.canEdit, read.plan.map(_.formations.map(_.name)).contains(List("Open", "Close")),
            read.plan.get.at(5).spots("1") == (-0.5, 0.5),
            other._2.fromJson[StageSheet].toOption.get.plan.isEmpty,
            sheet._1 == Status.Ok, sheet._2.startsWith("%PDF"),
          )
      })
    } @@ withDb,
    test("an admin picks piece leaders, who post only for their own pieces") {
      ZIO.scoped(withVideos.flatMap { (r, videos) =>
        val cara  = Some("cara.leads@gmail.com")   // how she signs in
        val typed = "Cara.Leads@GOOGLEMAIL.com"     // how the admin typed it
        val cues  = CueSheet(List(Cue("c1", "Intro", 1.0)))
        val video = VideoEdit(Butte.Uprising, "Opening")
        for
          _         <- uploaded(videos, "v1")
          _         <- call(r, Method.GET, "/api/videos", cara)  // she has opened the app
          notAdmin  <- call(r, Method.GET, "/api/leaders", bill, granted = true)
          before    <- call(r, Method.PUT, s"/api/music/${Butte.Uprising}", cara, cues.toJson)
          added     <- call(r, Method.POST, "/api/leaders", bill, LeaderForm(Butte.Uprising, typed).toJson, admin = true)
          badEmail  <- call(r, Method.POST, "/api/leaders", bill, LeaderForm(Butte.Uprising, "nope").toJson, admin = true)
          own       <- call(r, Method.PUT, s"/api/music/${Butte.Uprising}", cara, cues.toJson)
          other     <- call(r, Method.PUT, s"/api/music/${Butte.Disco}", cara, cues.toJson)
          sheet     <- call(r, Method.GET, s"/api/music/${Butte.Disco}", cara)
          list      <- call(r, Method.GET, "/api/videos", cara)
          posted    <- call(r, Method.PUT, "/api/videos/v1", cara, video.toJson)
          elsewhere <- call(r, Method.POST, "/api/videos/uploads", cara, UploadRequest(Butte.Disco, 1000).toJson)
          moved     <- call(r, Method.PUT, "/api/videos/v1", cara, video.copy(piece = Butte.Disco).toJson)
          todo      <- call(r, Method.POST, "/api/todos", cara, TodoForm("Black socks", Some(Butte.Uprising)).toJson)
          todoElse  <- call(r, Method.POST, "/api/todos", cara, TodoForm("Black socks", Some(Butte.Disco)).toJson)
          removed   <- call(r, Method.POST, "/api/leaders/remove", bill, LeaderForm(Butte.Uprising, typed).toJson, admin = true)
          after     <- call(r, Method.PUT, s"/api/music/${Butte.Uprising}", cara, cues.toJson)
        yield
          val board = added._2.fromJson[LeaderBoard].toOption.get
          assertTrue(
            notAdmin._1 == Status.Forbidden,
            before._1 == Status.Forbidden,
            board.leaders == List(PieceLeader(Butte.Uprising, "caraleads@gmail.com")),
            board.people.contains("caraleads@gmail.com"),
            badEmail._1 == Status.BadRequest,
            own._1 == Status.Ok,
            other._1 == Status.Forbidden,
            !sheet._2.fromJson[MusicSheet].toOption.get.canEdit,
            list._2.fromJson[VideoList].toOption.get.leads == Set(Butte.Uprising),
            posted._1 == Status.Ok,
            elsewhere._1 == Status.Forbidden,
            moved._1 == Status.Forbidden,
            todo._1 == Status.Ok,
            todoElse._1 == Status.Forbidden,
            removed._2.fromJson[LeaderBoard].toOption.get.leaders.isEmpty,
            after._1 == Status.Forbidden,
          )
      })
    } @@ withDb,
    test("everyone reads a piece's cues; only grant holders and admins save them") {
      ZIO.scoped(routes.flatMap { r =>
        val path = s"/api/music/${Butte.Uprising}"
        val marked = CueSheet(List(Cue("c2", "Chevron", 60.3), Cue("c1", " Intro ", 0.8)), bpm = 128, firstBeat = 0.334)
        for
          fresh   <- call(r, Method.GET, path, None)
          dancer  <- call(r, Method.PUT, path, ana, marked.toJson)
          anon    <- call(r, Method.PUT, path, None, marked.toJson)
          saved   <- call(r, Method.PUT, path, bill, marked.toJson, granted = true)
          seen    <- call(r, Method.GET, path, ana)
          leader  <- call(r, Method.GET, path, bill, admin = true)
          bad     <- call(r, Method.PUT, path, bill, marked.copy(bpm = 0).toJson, admin = true)
          nowhere <- call(r, Method.GET, "/api/music/ballet", ana)
          other   <- call(r, Method.GET, s"/api/music/${Butte.Disco}", ana)
        yield
          val read = seen._2.fromJson[MusicSheet].toOption.get
          assertTrue(
            fresh._2.fromJson[MusicSheet].toOption.get == MusicSheet(Butte.Uprising, CueSheet.defaultFor(Butte.Uprising), canEdit = false),
            dancer._1 == Status.Forbidden,
            anon._1 == Status.Unauthorized,
            saved._1 == Status.Ok,
            read.sheet.cues.map(_.name) == List("Intro", "Chevron"),
            !read.canEdit,
            leader._2.fromJson[MusicSheet].toOption.get.canEdit,
            bad._1 == Status.BadRequest,
            nowhere._1 == Status.NotFound,
            other._2.fromJson[MusicSheet].toOption.get.sheet.cues.isEmpty,
          )
      })
    } @@ withDb,
    test("leaders must choose a piece when posting or editing a to-do") {
      ZIO.scoped(routes.flatMap { r =>
        val form = TodoForm("  Bring knee pads ", Some(Butte.Disco))
        for
          dancer  <- call(r, Method.POST, "/api/todos", ana, form.toJson)
          added   <- call(r, Method.POST, "/api/todos", bill, form.toJson, granted = true)
          t        = added._2.fromJson[Todo].toOption.get
          all     <- call(r, Method.POST, "/api/todos", bill, TodoForm("Black clothes").toJson, admin = true)
          clear   <- call(r, Method.PUT, s"/api/todos/${t.id}", bill, TodoForm("Black clothes").toJson, granted = true)
          other   <- call(r, Method.POST, "/api/todos", bill, TodoForm("Black clothes", Some(Butte.Uprising)).toJson, admin = true)
          bad     <- call(r, Method.POST, "/api/todos", bill, TodoForm(" ", Some("ballet")).toJson, admin = true)
          seen    <- call(r, Method.GET, "/api/todos", None)
          ticked  <- call(r, Method.PUT, "/api/me", ana, Prefs(Set(Butte.Disco), done = Set(t.id),
                       own = List(OwnTodo("o", "Wax wheels", piece = Some(Butte.Disco)))).toJson)
          edited  <- call(r, Method.PUT, s"/api/todos/${t.id}", bill, form.copy(text = "Bring knee and elbow pads").toJson, granted = true)
          removed <- call(r, Method.DELETE, s"/api/todos/${t.id}", bill, granted = true)
          hidden  <- call(r, Method.GET, "/api/todos", None)
          undone  <- call(r, Method.POST, s"/api/todos/${t.id}/restore", bill, granted = true)
          back    <- call(r, Method.GET, "/api/todos", None)
        yield
          val list = seen._2.fromJson[TodoList].toOption.get
          assertTrue(
            dancer._1 == Status.Forbidden,
            t == Todo(t.id, "Bring knee pads", Some(Butte.Disco)),
            all._1 == Status.BadRequest, all._2.contains("Choose a piece"),
            clear._1 == Status.BadRequest,
            other._1 == Status.Ok, list.todos.map(_.piece) == List(Some(Butte.Disco), Some(Butte.Uprising)),
            bad._1 == Status.BadRequest,
            list.todos.map(_.text) == List("Bring knee pads", "Black clothes"), !list.canEdit,
            ticked._1 == Status.Ok, ticked._2.fromJson[Prefs].toOption.get.own.head.piece.contains(Butte.Disco),
            edited._1 == Status.Ok,
            removed._1 == Status.NoContent,
            hidden._2.fromJson[TodoList].toOption.get.todos.map(_.text) == List("Black clothes"),
            undone._1 == Status.NoContent,
            back._2.fromJson[TodoList].toOption.get.todos.map(_.text) == List("Bring knee and elbow pads", "Black clothes"),
          )
      })
    } @@ withDb,
  )
