package com.billding.dance

import com.billding.platform.db.{Sql, TestDatabase}
import com.billding.platform.hosting.{Access, SignedInUser}
import zio.*
import zio.http.*
import zio.json.*
import com.billding.platform.testkit.Calls.call
import zio.test.*

object DanceApiSpec extends ZIOSpecDefault:
  /** YouTube as the tests see it: every id is a video, except "privat00000". */
  private object FakeYouTube extends YouTubeLookup:
    def details(id: String) = id match
      case "privat00000" => ZIO.none
      case _             => ZIO.some(YouTubeDetails(s"Title of $id", s"About $id"))

  private val routes = TestDatabase.pool(DanceApp.Schema).flatMap(Api.routes(_, FakeYouTube))

  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  private val ana  = Some("ana@example.com")
  private val bill = Some("bill@example.com")

  def spec = suite("Dance")(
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
    test("a watch page's description is read with its escapes; a page without one gives none") {
      val page = "\"videoId\":\"x\",\"shortDescription\":\"Counts 1\\u201332 \\\"slow\\\"\\nThen fast\",\"isCrawlable\":true"
      assertTrue(
        YouTubeLookup.description(page) == "Counts 1–32 \"slow\"\nThen fast",
        YouTubeLookup.description("<html>consent</html>") == "",
      )
    },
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
    test("a title edit doesn't make a week-old video new again") {
      ZIO.scoped {
        for
          ds <- TestDatabase.pool(DanceApp.Schema)
          videos = Videos(ds)
          clip = Video("earlier", Butte.Uprising, "Opening", "example0001")
          _ <- videos.add(clip, "ana@example.com")
          _ <- Sql(ds, "dance")("age-clip") { c =>
            c.createStatement().executeUpdate("UPDATE videos SET created_at = now() - interval '7 days' WHERE id = 'earlier'")
          }
          _ <- videos.update(clip.copy(title = "Opening counts"))
          _ <- videos.add(clip.copy(id = "today"), "ana@example.com")
          listed <- videos.all(leads = Set.empty)
        yield assertTrue(listed.videos.map(_.id) == List("earlier", "today"), listed.recentIds == Set("today"))
      }
    } @@ withDb,
    test("anyone can watch; only grant holders and admins add, edit, remove and restore videos") {
      ZIO.scoped(routes.flatMap { r =>
        val form = VideoForm(Butte.Uprising, "https://youtu.be/dQw4w9WgXcQ?t=75")
        for
          visitor <- call(r, Method.GET, "/api/videos", None)
          anon    <- call(r, Method.POST, "/api/videos", None, form.toJson)
          dancer  <- call(r, Method.POST, "/api/videos", ana, form.toJson)
          added   <- call(r, Method.POST, "/api/videos", ana, form.toJson, granted = true)
          v        = added._2.fromJson[Video].toOption.get
          seen    <- call(r, Method.GET, "/api/videos", ana)
          leader  <- call(r, Method.GET, "/api/videos", bill, granted = true)
          edited  <- call(r, Method.PUT, s"/api/videos/${v.id}", bill, form.copy(link = "https://youtu.be/other000001").toJson, admin = true)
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
          v == Video(v.id, Butte.Uprising, "Title of dQw4w9WgXcQ", "dQw4w9WgXcQ", 75, "About dQw4w9WgXcQ"),
          seen._2.fromJson[VideoList] == Right(VideoList(List(v), canEdit = false, recentIds = Set(v.id))),
          leader._2.fromJson[VideoList].toOption.get.canEdit,
          edited._1 == Status.Ok, edited._2.fromJson[Video].toOption.get.title == "Title of other000001",
          badLink._1 == Status.BadRequest, badLink._2.contains("YouTube"),
          gone._1 == Status.NotFound,
          noDel._1 == Status.Forbidden,
          deleted._1 == Status.NoContent,
          after._2.fromJson[VideoList] == Right(VideoList(Nil, canEdit = false)),
          noUndo._1 == Status.Forbidden,
          undone._1 == Status.NoContent,
          back._2.fromJson[VideoList].toOption.get.videos.map(_.title) == List("Title of other000001"),
          twice._1 == Status.NotFound,
        )
      })
    } @@ withDb,
    test("a private video is refused; if YouTube is down, an edit keeps the saved title") {
      ZIO.scoped(Ref.make(false).flatMap { down =>
        val youtube = new YouTubeLookup:
          def details(id: String) = down.get.flatMap(d => if d then ZIO.fail(YouTubeLookup.Unreachable("oembed", 0)) else FakeYouTube.details(id))
        TestDatabase.pool(DanceApp.Schema).flatMap(Api.routes(_, youtube)).flatMap { r =>
          def form(id: String, piece: String = Butte.Uprising) = VideoForm(piece, s"https://youtu.be/$id").toJson
          for
            priv    <- call(r, Method.POST, "/api/videos", ana, form("privat00000"), granted = true)
            added   <- call(r, Method.POST, "/api/videos", ana, form("dQw4w9WgXcQ"), granted = true)
            v        = added._2.fromJson[Video].toOption.get
            _       <- down.set(true)
            offline <- call(r, Method.POST, "/api/videos", ana, form("aaaaaaaaaaa"), granted = true)
            moved   <- call(r, Method.PUT, s"/api/videos/${v.id}", ana, form("dQw4w9WgXcQ", Butte.Disco), granted = true)
          yield assertTrue(
            priv._1 == Status.BadRequest, priv._2.contains("public or unlisted"),
            offline._1 == Status.BadGateway,
            moved._1 == Status.Ok,
            moved._2.fromJson[Video] == Right(v.copy(piece = Butte.Disco)),
          )
        }
      })
    } @@ withDb,
    test("a video keeps where the song lines up with it, until a leader changes or clears it") {
      ZIO.scoped(routes.flatMap { r =>
        val form = VideoForm(Butte.Uprising, "https://youtu.be/dQw4w9WgXcQ", musicOffset = Some(83.4567))
        def listed = call(r, Method.GET, "/api/videos", None).map(_._2.fromJson[VideoList].toOption.get.videos.map(_.musicOffset))
        for
          added   <- call(r, Method.POST, "/api/videos", ana, form.toJson, granted = true)
          v        = added._2.fromJson[Video].toOption.get
          first   <- listed
          _       <- call(r, Method.PUT, s"/api/videos/${v.id}", ana, form.copy(musicOffset = Some(-3.25)).toJson, granted = true)
          second  <- listed
          _       <- call(r, Method.PUT, s"/api/videos/${v.id}", ana, form.copy(musicOffset = None).toJson, granted = true)
          cleared <- listed
          tooFar  <- call(r, Method.PUT, s"/api/videos/${v.id}", ana, form.copy(musicOffset = Some(1e6)).toJson, granted = true)
        yield assertTrue(
          first == List(Some(83.457)), second == List(Some(-3.25)), cleared == List(None),
          tooFar._1 == Status.BadRequest, tooFar._2.contains("line up"),
        )
      })
    } @@ withDb,
    test("leaders reorder videos by trading neighbours; new ones go last") {
      ZIO.scoped(routes.flatMap { r =>
        def add(id: String) = call(r, Method.POST, "/api/videos", ana, VideoForm(Butte.Uprising, id).toJson, granted = true)
          .map(_._2.fromJson[Video].toOption.get.id)
        def order = call(r, Method.GET, "/api/videos", None).map(_._2.fromJson[VideoList].toOption.get.videos.map(_.youtube))
        def swap(a: String, b: String, who: Option[String] = ana, granted: Boolean = true) =
          call(r, Method.POST, s"/api/videos/$a/swap/$b", who, granted = granted).map(_._1)
        for
          a       <- add("aaaaaaaaaaa")
          b       <- add("bbbbbbbbbbb")
          c       <- add("ccccccccccc")
          first   <- order
          up      <- swap(c, b)
          second  <- order
          dancer  <- swap(a, b, granted = false)
          missing <- swap(a, "nope")
          third   <- order
        yield assertTrue(
          first == List("aaaaaaaaaaa", "bbbbbbbbbbb", "ccccccccccc"),
          up == Status.NoContent,
          second == List("aaaaaaaaaaa", "ccccccccccc", "bbbbbbbbbbb"),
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
    test("an admin picks piece leaders, who post only for their own pieces") {
      ZIO.scoped(routes.flatMap { r =>
        val cara  = Some("cara.leads@gmail.com")   // how she signs in
        val typed = "Cara.Leads@GOOGLEMAIL.com"     // how the admin typed it
        val cues  = CueSheet(List(Cue("c1", "Intro", 1.0)))
        val video = VideoForm(Butte.Uprising, "https://youtu.be/dQw4w9WgXcQ")
        for
          _         <- call(r, Method.GET, "/api/videos", cara)  // she has opened the app
          notAdmin  <- call(r, Method.GET, "/api/leaders", bill, granted = true)
          before    <- call(r, Method.PUT, s"/api/music/${Butte.Uprising}", cara, cues.toJson)
          added     <- call(r, Method.POST, "/api/leaders", bill, LeaderForm(Butte.Uprising, typed).toJson, admin = true)
          badEmail  <- call(r, Method.POST, "/api/leaders", bill, LeaderForm(Butte.Uprising, "nope").toJson, admin = true)
          own       <- call(r, Method.PUT, s"/api/music/${Butte.Uprising}", cara, cues.toJson)
          other     <- call(r, Method.PUT, s"/api/music/${Butte.Disco}", cara, cues.toJson)
          sheet     <- call(r, Method.GET, s"/api/music/${Butte.Disco}", cara)
          list      <- call(r, Method.GET, "/api/videos", cara)
          posted    <- call(r, Method.POST, "/api/videos", cara, video.toJson)
          elsewhere <- call(r, Method.POST, "/api/videos", cara, video.copy(piece = Butte.Disco).toJson)
          v          = posted._2.fromJson[Video].toOption.get
          moved     <- call(r, Method.PUT, s"/api/videos/${v.id}", cara, video.copy(piece = Butte.Disco).toJson)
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
