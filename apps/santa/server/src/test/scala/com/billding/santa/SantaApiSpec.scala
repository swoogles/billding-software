package com.billding.santa

import com.billding.platform.hosting.SignedInUser
import com.billding.platform.db.TestDatabase
import com.billding.platform.mail.Mailer
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

/** The API end to end against a real (throwaway) database, with emails recorded, never sent.
  * Above all: nobody sees an exchange they aren't in, and nobody but the giver learns a pairing.
  */
object SantaApiSpec extends ZIOSpecDefault:
  private val Organizer = "org@example.com"
  private val people = List(
    Member("Ana", "ana@example.com", "A"), Member("Ben", "ben@example.com", "A"),
    Member("Dee", "dee@example.com", "B"), Member("Eli", "eli@example.com", "B"),
  )
  private val Url = "https://santa.example.com"

  final case class Setup(routes: Routes[Any, Response], mail: Mailer.Recording)

  private val setup: ZIO[Scope, Throwable, Setup] =
    for
      ds     <- TestDatabase.pool(SantaApp.Schema)
      mail   <- Mailer.recording
      routes <- SantaApp.build(SantaStore(ds), Some(mail), Url, SantaConfig.Spacing(0, 0))
    yield Setup(routes, mail)

  private def call(routes: Routes[Any, Response], method: Method, path: String, as: String, body: String = "", granted: Boolean = false) =
    val base = Request(method = method, url = URL.decode(path).toOption.get, body = Body.fromString(body))
    val req  = SignedInUser.claim(base, as, None, granted)
    ZIO.scoped(routes.runZIO(req).flatMap(r => r.body.asString.map(r.status -> _)))

  private def json[A: JsonDecoder](s: String): A = s.fromJson[A].fold(e => throw Exception(s"$e: $s"), identity)

  /** Organizer starts an exchange, lists the four people, and draws for 2026. */
  private def drawn(s: Setup): Task[(String, String)] =
    val r = s.routes
    for
      created <- call(r, Method.POST, "/api/exchanges", Organizer, NewExchange("Cousins", "$50").toJson, granted = true)
      id       = json[Created](created._2).id
      lines    = people.map(p => s"${p.name}, ${p.email}, ${p.household}").mkString("\n")
      _       <- call(r, Method.PUT, s"/api/exchanges/$id/members", Organizer, SaveMembers(lines).toJson)
      drew    <- call(r, Method.POST, s"/api/exchanges/$id/draws", Organizer, StartDraw(2026, "hr", "Cousins").toJson)
      draws    = json[List[DrawStatus]](drew._2)
    yield (id, draws.head.id)

  /** Waits until the sender has sent `n` letters. */
  private def letters(s: Setup, n: Int) =
    s.mail.sent.get.repeatUntil(_.size >= n).timeout(10.seconds).someOrFail(Exception("letters not sent"))

  def spec = suite("Secret Santa API")(
    test("only granted people may start an exchange") {
      ZIO.scoped(setup.flatMap { s =>
        for
          refused <- call(s.routes, Method.POST, "/api/exchanges", "ana@example.com", NewExchange("Mine", "").toJson)
          allowed <- call(s.routes, Method.POST, "/api/exchanges", "ana@example.com", NewExchange("Mine", "").toJson, granted = true)
        yield assertTrue(refused._1 == Status.Forbidden, allowed._1 == Status.Ok)
      })
    },
    test("the real draw needs the exchange's name typed, and only once a year") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (id, _)  <- drawn(s)
          wrong    <- call(s.routes, Method.POST, s"/api/exchanges/$id/draws", Organizer, StartDraw(2026, "hr", "cousins?").toJson)
          again    <- call(s.routes, Method.POST, s"/api/exchanges/$id/draws", Organizer, StartDraw(2026, "hr", "Cousins").toJson)
        yield assertTrue(wrong._1 == Status.BadRequest, again._1 == Status.Conflict)
      })
    },
    test("each giver gets one letter naming their own recipient, and sees only that recipient") {
      ZIO.scoped(setup.flatMap { s =>
        for
          _     <- drawn(s)
          sent  <- letters(s, people.size)
          homes <- ZIO.foreach(people)(p => call(s.routes, Method.GET, "/api/home", p.email).map(r => p -> json[Home](r._2)))
        yield
          val recipientOf = homes.map((p, h) => p.email -> h.exchanges.head.draws.head.recipient.get.name).toMap
          assertTrue(
            sent.map(_._1).sorted == people.map(_.email).sorted,
            sent.forall((to, _, text) => text.contains(recipientOf(to))),
            recipientOf.values.toSet == people.map(_.name).toSet,
            homes.forall((p, h) => people.find(_.name == recipientOf(p.email)).exists(_.household != p.household)),
          )
      })
    },
    test("people outside an exchange see nothing of it, and can't touch its draw") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (id, draw) <- drawn(s)
          stranger   <- call(s.routes, Method.GET, "/api/home", "stranger@example.com").map(r => json[Home](r._2))
          peek       <- call(s.routes, Method.GET, s"/api/exchanges/$id", "stranger@example.com")
          memberPeek <- call(s.routes, Method.GET, s"/api/exchanges/$id", "ana@example.com")
          wish       <- call(s.routes, Method.PUT, s"/api/draws/$draw/wishes", "stranger@example.com", SaveWishes("a pony").toJson)
          buy        <- call(s.routes, Method.PUT, s"/api/draws/$draw/bought", "stranger@example.com", SaveBought(true).toJson)
          remind     <- call(s.routes, Method.POST, s"/api/draws/$draw/remind", "ana@example.com", Remind(true).toJson)
        yield assertTrue(
          stranger.exchanges.isEmpty,
          peek._1 == Status.NotFound, memberPeek._1 == Status.NotFound,
          wish._1 == Status.NotFound, buy._1 == Status.NotFound, remind._1 == Status.NotFound,
        )
      })
    },
    test("the organizer sees progress per person but never who has whom") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (id, draw) <- drawn(s)
          _          <- letters(s, people.size)
          _          <- call(s.routes, Method.PUT, s"/api/draws/$draw/wishes", "ana@example.com", SaveWishes("Socks").toJson)
          _          <- call(s.routes, Method.PUT, s"/api/draws/$draw/bought", "dee@example.com", SaveBought(true).toJson)
          raw        <- call(s.routes, Method.GET, s"/api/exchanges/$id", Organizer)
          view        = json[Organizer](raw._2)
          ana         = view.draws.head.people.find(_.name == "Ana").get
          dee         = view.draws.head.people.find(_.name == "Dee").get
        yield assertTrue(
          view.draws.head.people.size == 4,
          view.draws.head.people.forall(_.emailed),
          ana.hasWishes, !ana.bought, dee.bought, !dee.hasWishes,
          // The only names in the reply are the people themselves: no receiver field anywhere.
          !raw._2.contains("receiver"), !raw._2.contains("recipient"),
        )
      })
    },
    test("a recipient's wishes reach their giver alone, who is emailed once when the list first appears") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (_, draw) <- drawn(s)
          _         <- letters(s, people.size)
          _         <- call(s.routes, Method.PUT, s"/api/draws/$draw/wishes", "ana@example.com", SaveWishes("Socks").toJson)
          _         <- call(s.routes, Method.PUT, s"/api/draws/$draw/wishes", "ana@example.com", SaveWishes("Socks, warm").toJson)
          _         <- ZIO.sleep(300.millis).withClock(Clock.ClockLive)
          homes     <- ZIO.foreach(people)(p => call(s.routes, Method.GET, "/api/home", p.email).map(r => p.email -> json[Home](r._2)))
          mail      <- s.mail.sent.get
        yield
          val seeing = homes.filter(_._2.exchanges.head.draws.head.recipient.exists(_.wishes.contains("Socks, warm"))).map(_._1)
          val told   = mail.drop(people.size).filter(_._2.contains("wish list is in")).map(_._1)
          assertTrue(seeing.size == 1, told == seeing,
            homes.find(_._1 == "ana@example.com").exists(_._2.exchanges.head.draws.head.myWishes.contains("Socks, warm")))
      })
    } @@ TestAspect.withLiveClock,
    test("reminders go to whoever is behind, and not twice in a day") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (_, draw) <- drawn(s)
          _         <- letters(s, people.size)
          _         <- call(s.routes, Method.PUT, s"/api/draws/$draw/wishes", "ana@example.com", SaveWishes("Socks").toJson)
          first     <- call(s.routes, Method.POST, s"/api/draws/$draw/remind", Organizer, Remind(true).toJson).map(r => json[Reminded](r._2))
          second    <- call(s.routes, Method.POST, s"/api/draws/$draw/remind", Organizer, Remind(true).toJson).map(r => json[Reminded](r._2))
        // Three have no list; Ana's giver has a list to shop from.
        yield assertTrue(first.sent == 4, second.sent == 0, second.skipped == 4)
      })
    } @@ TestAspect.withLiveClock,
  ) @@ TestAspect.sequential @@ TestAspect.withLiveClock @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore)
