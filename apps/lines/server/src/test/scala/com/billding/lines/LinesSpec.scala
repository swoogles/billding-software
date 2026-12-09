package com.billding.lines

import com.billding.platform.db.TestDatabase
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

object PlaysSpec extends ZIOSpecDefault:
  private val SpeechLine = """^[A-Z][A-Z0-9.'\- ]*[A-Z0-9.](?:\s*&\s*[A-Z][A-Z0-9.'\- ]*[A-Z0-9.])*\s*:.*""".r

  private def text(id: String) =
    String(getClass.getClassLoader.getResourceAsStream(s"lines/plays/$id.txt").readAllBytes(), "UTF-8")

  def spec = suite("The bundled plays")(
    Plays.all.map { play =>
      test(s"${play.title} parses whole: every speech, its acts and scenes, and nothing stray") {
        val raw    = text(play.id)
        val script = Script.parse(raw)
        val speeches = script.blocks.count(_.isInstanceOf[Block.Speech])
        val stray    = script.blocks.collect { case Block.Direction(t) if !Script.isDirection(t) => t }
        assertTrue(
          script.title == play.title,
          speeches == raw.linesIterator.count(SpeechLine.matches),
          speeches > 400,
          script.characters.size > 10,
          script.sections.size >= 9,
          stray.isEmpty,
        )
      }
    }*
  )

object LinesApiSpec extends ZIOSpecDefault:
  private def call(routes: Routes[Any, Response], method: Method, path: String, as: Option[String], body: String = "") =
    val base = Request(method = method, url = URL.decode(path).toOption.get, body = Body.fromString(body))
    ZIO.scoped(routes.runZIO(as.fold(base)(SignedInUser.claim(base, _, None))).flatMap(r => r.body.asString.map(r.status -> _)))

  private val routes = TestDatabase.pool(LinesApp.Schema).map(ds => Api(ScriptStore(ds)).routes)

  private val play = "# Watch Hill practice\n\nTAMMY: I'm bored.\n\nCHARLIE: We could play Monopoly?\n"

  def spec = suite("Lines")(
    test("every public play is served, to anyone, and listed as a public path") {
      for
        // Plays never touch the store, so no database is needed here.
        api   <- ZIO.succeed(Api(ScriptStore(null)).routes)
        plays <- ZIO.foreach(Plays.all)(p => call(api, Method.GET, Plays.path(p.id), None))
      yield assertTrue(
        plays.forall((s, body) => s == Status.Ok && body.startsWith("# ")),
        Plays.all.forall(p => LinesApp.publicPaths.contains(Plays.path(p.id))),
      )
    },
    test("everything the offline worker saves is open without signing in") {
      assertTrue(LinesApp.web.shellFiles.forall(LinesApp.publicPaths.contains))
    },
    test("your scripts need signing in, and a script with no speeches is refused, saying how to write one") {
      ZIO.scoped(routes.flatMap { r =>
        for
          anonymous <- call(r, Method.GET, "/api/mine", None)
          bad       <- call(r, Method.POST, "/api/mine", Some("ana@example.com"), SaveScript("Just some prose, no speakers.").toJson)
        yield assertTrue(anonymous._1 == Status.Unauthorized, bad._1 == Status.BadRequest, bad._2.contains("capitals and a colon"))
      })
    } @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore),
    test("a script is its owner's alone: others can't list, open, change or delete it") {
      ZIO.scoped(routes.flatMap { r =>
        for
          saved  <- call(r, Method.POST, "/api/mine", Some("ana@example.com"), SaveScript(play).toJson).map(x => x._2.fromJson[Saved].toOption.get)
          own    <- call(r, Method.GET, s"/api/mine/${saved.id}", Some("ana@example.com")).map(x => x._2.fromJson[MyScript].toOption.get)
          list   <- call(r, Method.GET, "/api/mine", Some("ben@example.com"))
          peek   <- call(r, Method.GET, s"/api/mine/${saved.id}", Some("ben@example.com"))
          change <- call(r, Method.PUT, s"/api/mine/${saved.id}", Some("ben@example.com"), SaveScript(play + "\nBEN: Mine now.").toJson)
          drop   <- call(r, Method.DELETE, s"/api/mine/${saved.id}", Some("ben@example.com"))
          still  <- call(r, Method.GET, s"/api/mine/${saved.id}", Some("ana@example.com"))
        yield assertTrue(
          saved.title == "Watch Hill practice", saved.characters == 2, own.text == play,
          list._2 == "[]", peek._1 == Status.NotFound, change._1 == Status.NotFound, drop._1 == Status.NotFound,
          still._1 == Status.Ok,
        )
      })
    } @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore),
  ) @@ TestAspect.sequential
