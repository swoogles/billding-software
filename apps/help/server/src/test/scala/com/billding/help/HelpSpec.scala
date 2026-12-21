package com.billding.help

import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.{Access, AppContext}
import com.billding.platform.push.{Vault, WebPush}
import com.billding.platform.testkit.Calls.call
import java.io.ByteArrayOutputStream
import java.time.Instant
import java.util.Base64
import org.apache.pdfbox.pdmodel.{PDDocument, PDPage, PDPageContentStream}
import org.apache.pdfbox.pdmodel.font.{PDType1Font, Standard14Fonts}
import scala.util.{Try, Using}
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

object HelpSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore
  private val context = AppContext("https://help.example.org")
  private val a = Some("a@example.org")
  private val b = Some("b@example.org")
  private def vault = Vault(new Array[Byte](32))
  private def json(edit: Change) = edit.toJson
  private def read(r: (Status, String)) = r._2.fromJson[State].toOption.get

  private[help] def pdf(): String = Using.resource(new PDDocument()) { doc =>
    val page = PDPage()
    doc.addPage(page)
    Using.resource(new PDPageContentStream(doc, page)) { out =>
      out.beginText()
      out.setFont(PDType1Font(Standard14Fonts.FontName.HELVETICA), 12)
      out.newLineAtOffset(30, 700)
      out.showText("A short sample sentence. Another sample sentence.")
      out.endText()
    }
    val out = ByteArrayOutputStream()
    doc.save(out)
    Base64.getEncoder.encodeToString(out.toByteArray)
  }

  def spec = suite("Help")(
    test("grant-only, four choices and a matching suggestion") {
      val lib = Library(cards = List(Highlight("any", None, None), Highlight("specific", Some(2), None)))
      assertTrue(HelpApp.access == Access.Members(Set.empty), lib.valid(Nil),
        !lib.copy(friends = List(Friend("Name", "tel:911"))).valid(Nil),
        lib.suggest(Some(2), 0).exists(_.text == "specific"), lib.suggest(Some(1), 0).exists(_.text == "any"),
        HelpApp.web.serviceWorker.contains("Have a moment?"))
    },
    test("the vault authenticates purpose and owner") {
      val v = vault
      val data = "private sample".getBytes
      val bytes = v.seal("profile:a", data)
      assertTrue(v.open("profile:a", bytes).sameElements(data), Try(v.open("profile:b", bytes)).isFailure,
        !v.seal("profile:a", data).sameElements(bytes))
    },
    test("daily time follows local daylight saving changes and only allows push services") {
      val next = Store.next(Instant.parse("2026-03-07T16:00:00Z"), Reminder("09:00", "America/Denver", false))
      assertTrue(next == Instant.parse("2026-03-08T15:00:00Z"),
        !WebPush.valid("https://fcm.googleapis.com@example.org/test"), !WebPush.valid("http://localhost/"),
        WebPush.valid("https://web.push.apple.com/example"))
    },
    test("agent offers only check-in choices, records privately and rejects replays") {
      ZIO.scoped {
        for
          ds <- TestDatabase.pool("help")
          r <- HelpApp.build(ds, vault, context)
          ctx = com.billding.platform.hosting.AppTool.Context("https://help.example", req => ZIO.scoped(
            r.runZIO(com.billding.platform.hosting.SignedInUser.claim(req, a.get, None))
              .flatMap(_.body.asString).mapError(_.getMessage)))
          options <- HelpTools.all.head.run(ctx, Map.empty)
          revision = options.fromJson[zio.json.ast.Json.Obj].toOption.get.get("revision").flatMap(_.asString).get
          word = options.fromJson[zio.json.ast.Json.Obj].toOption.get.get("groups").flatMap(_.asArray).get.head
            .asObject.get.get("words").flatMap(_.asArray).get.head.asString.get
          args = Map("group" -> "Good", "word" -> word, "revision" -> revision)
          save = HelpTools.all.last
          bad <- save.run(ctx, args.updated("group", "Down")).either
          moment <- save.run(ctx, args)
          replay <- save.run(ctx, args).either
          mine <- call(r, Method.GET, "/api/me", a)
          other <- call(r, Method.GET, "/api/me", b)
        yield assertTrue(!options.contains("friends"), !options.contains("cards"), Feelings.pool(Library(), 0).contains(word),
          !Feelings.pool(Library(), 2).contains(word), bad.isLeft, replay.isLeft, moment.contains(word), read(mine).moments.size == 1, read(other).moments.isEmpty)
      }
    } @@ withDb,
    test("check-ins are private, revisions guard stale writes and invalid choices are rejected") {
      ZIO.scoped {
        for
          ds <- TestDatabase.pool("help")
          r <- HelpApp.build(ds, vault, context)
          anon <- call(r, Method.GET, "/api/me")
          initial <- call(r, Method.GET, "/api/me", a)
          path = "/api/me/" + read(initial).revision
          invalid <- call(r, Method.PUT, path, a, json(Change.Record(CheckIn(0, -1))))
          saved <- call(r, Method.PUT, path, a, json(Change.Record(CheckIn(0, 1))))
          stale <- call(r, Method.PUT, path, a, json(Change.Record(CheckIn(1, 1))))
          back <- call(r, Method.GET, "/api/me", a)
          other <- call(r, Method.GET, "/api/me", b)
          foreign <- call(r, Method.PUT, "/api/me/" + read(saved).revision, b, json(Change.Edit(Library())))
        yield assertTrue(anon._1 == Status.Unauthorized, invalid._1 == Status.BadRequest, stale._1 == Status.Conflict,
          read(saved).moments.head.word == "Hopeful", saved == back, read(other).moments.isEmpty, foreign._1 == Status.Conflict)
      }
    } @@ withDb,
    test("check-ins take any pool or personal word and keep an optional reflection note") {
      ZIO.scoped {
        for
          ds <- TestDatabase.pool("help")
          r <- HelpApp.build(ds, vault, context)
          initial <- call(r, Method.GET, "/api/me", a)
          long <- call(r, Method.PUT, "/api/me/" + read(initial).revision, a, json(Change.Record(CheckIn(2, 0, Some("x" * 23)))))
          pooled <- call(r, Method.PUT, "/api/me/" + read(initial).revision, a, json(Change.Record(CheckIn(2, 0, Some(" wistful ")))))
          own <- call(r, Method.PUT, "/api/me/" + read(pooled).revision, a, json(Change.Record(CheckIn(0, 0, Some("Sparkly")))))
          at = read(own).moments.head.at
          missing <- call(r, Method.PUT, "/api/me/" + read(own).revision, a, json(Change.Note(at + 1, "Q?", "hi")))
          noted <- call(r, Method.PUT, "/api/me/" + read(own).revision, a, json(Change.Note(at, "What helped?", " A walk. ")))
        yield assertTrue(long._1 == Status.BadRequest, read(pooled).moments.head.word == "Wistful",
          read(pooled).moments.head.group == "Down", read(own).moments.head.word == "Sparkly",
          missing._1 == Status.NotFound, read(noted).moments.head.note.contains("A walk."),
          read(noted).moments.head.prompt.contains("What helped?"))
      }
    } @@ withDb,
    test("extract a PDF, enforce ownership, and remove its highlights with it") {
      ZIO.scoped {
        for
          ds <- TestDatabase.pool("help")
          r <- HelpApp.build(ds, vault, context)
          initial <- call(r, Method.GET, "/api/me", a)
          path = "/api/documents/" + read(initial).revision
          bad <- call(r, Method.PUT, path, a, Upload("bad.pdf", "AA==").toJson)
          uploaded <- call(r, Method.PUT, path, a, Upload("sample.pdf", pdf()).toJson)
          result = uploaded._2.fromJson[Imported].toOption.get
          id = result.document.id
          download = "/api/documents/" + id
          other <- call(r, Method.GET, download, b)
          restricted <- call(r, Method.GET, download + "/excerpts", b)
          again <- call(r, Method.GET, download + "/excerpts", a)
          mine <- call(r, Method.GET, download, a)
          lib = Library(cards = List(Highlight(result.excerpts.head, None, Some(id))))
          saved <- call(r, Method.PUT, "/api/me/" + result.state.revision, a, json(Change.Edit(lib)))
          removed <- call(r, Method.PUT, "/api/me/" + read(saved).revision, a, json(Change.RemoveDocument(id)))
          gone <- call(r, Method.GET, download, a)
        yield assertTrue(bad._1 == Status.BadRequest, other._1 == Status.NotFound, mine._1 == Status.Ok,
          restricted._1 == Status.NotFound, again._2.fromJson[List[String]] == Right(result.excerpts),
          result.excerpts.head == "A short sample sentence.", read(removed).library.cards.isEmpty, gone._1 == Status.NotFound)
      }
    } @@ withDb,
    test("one daily claim, survives restart, no network or personal payload in push test") {
      ZIO.scoped {
        val now = Instant.parse("2026-12-01T11:59:59Z")
        val endpoint = "https://fcm.googleapis.com/fake"
        for
          ds <- TestDatabase.pool("help")
          store = Store(ds, vault)
          initial <- store.load("person")
          saved <- store.change("person", initial.revision, Change.Daily(Some(com.billding.help.Schedule("12:00", "UTC", Some(endpoint)))), now)
          first <- Store(ds, vault).due(now.plusSeconds(1))
          second <- store.due(now.plusSeconds(2))
          next <- store.earliest
          push <- WebPush.load(ds, "help", vault, context.publicUrl)
          again <- WebPush.load(ds, "help", vault, context.publicUrl)
          request = push.request(endpoint, now)
          _ <- store.change("person", saved.revision, Change.Daily(None), now)
          off <- store.earliest
        yield assertTrue(first == List(Due("person", Some(endpoint))), second.isEmpty, next.contains(now.plusSeconds(86401)),
          push.publicKey == again.publicKey, request.bodyPublisher().get().contentLength() == 0, off.isEmpty)
      }
    } @@ withDb,
  )
