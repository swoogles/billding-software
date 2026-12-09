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
  /** The draw's year is checked against the clock, so the tests draw this year and next. */
  private val Year = java.time.Year.now(SantaApp.Zone).getValue

  final case class Setup(routes: Routes[Any, Response], mail: Mailer.Recording, store: SantaStore, ds: javax.sql.DataSource)

  private val setup: ZIO[Scope, Throwable, Setup] =
    for
      ds     <- TestDatabase.pool(SantaApp.Schema)
      mail   <- Mailer.recording
      store   = SantaStore(ds)
      routes <- SantaApp.build(store, Some(mail), Url, SantaConfig.Spacing(0, 0))
    yield Setup(routes, mail, store, ds)

  private def call(routes: Routes[Any, Response], method: Method, path: String, as: String, body: String = "", granted: Boolean = false, admin: Boolean = false) =
    val base = Request(method = method, url = URL.decode(path).toOption.get, body = Body.fromString(body))
    val req  = SignedInUser.claim(base, as, None, granted, admin)
    ZIO.scoped(routes.runZIO(req).flatMap(r => r.body.asString.map(r.status -> _)))

  private def json[A: JsonDecoder](s: String): A = s.fromJson[A].fold(e => throw Exception(s"$e: $s"), identity)

  /** Organizer starts an exchange, lists the four people, and draws for this year. */
  private def drawn(s: Setup): Task[(String, String)] =
    val r = s.routes
    for
      created <- call(r, Method.POST, "/api/exchanges", Organizer, NewExchange("Cousins", "$50").toJson, admin = true)
      id       = json[Created](created._2).id
      lines    = people.map(p => s"${p.name}, ${p.email}, ${p.household}").mkString("\n")
      _       <- call(r, Method.PUT, s"/api/exchanges/$id/members", Organizer, SaveMembers(lines).toJson)
      drew    <- call(r, Method.POST, s"/api/exchanges/$id/draws", Organizer, StartDraw(Year, "hr", "Cousins").toJson)
      draws    = json[List[DrawStatus]](drew._2)
    yield (id, draws.head.id)

  /** Waits until the sender has sent `n` letters. */
  private def letters(s: Setup, n: Int) =
    s.mail.sent.get.repeatUntil(_.size >= n).timeout(10.seconds).someOrFail(Exception("letters not sent"))

  def spec = suite("Secret Santa API")(
    test("only admins may start an exchange, for now: a grant isn't enough") {
      ZIO.scoped(setup.flatMap { s =>
        for
          refused <- call(s.routes, Method.POST, "/api/exchanges", "ana@example.com", NewExchange("Mine", "").toJson)
          granted <- call(s.routes, Method.POST, "/api/exchanges", "ana@example.com", NewExchange("Mine", "").toJson, granted = true)
          home    <- call(s.routes, Method.GET, "/api/home", "ana@example.com", granted = true).map(r => json[Home](r._2))
          allowed <- call(s.routes, Method.POST, "/api/exchanges", "ana@example.com", NewExchange("Mine", "").toJson, admin = true)
          adminHome <- call(s.routes, Method.GET, "/api/home", "ana@example.com", admin = true).map(r => json[Home](r._2))
        yield assertTrue(refused._1 == Status.Forbidden, granted._1 == Status.Forbidden, !home.canStart, allowed._1 == Status.Ok, adminHome.canStart)
      })
    },
    test("the real draw needs the exchange's name typed, and only once a year") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (id, _)  <- drawn(s)
          wrong    <- call(s.routes, Method.POST, s"/api/exchanges/$id/draws", Organizer, StartDraw(Year, "hr", "cousins?").toJson)
          again    <- call(s.routes, Method.POST, s"/api/exchanges/$id/draws", Organizer, StartDraw(Year, "hr", "Cousins").toJson)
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
    test("next year's draw avoids this year's pairs, and keeps to never-pairs; the organizer sees the rules, not the pairs") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (id, _)   <- drawn(s)
          homes     <- ZIO.foreach(people)(p => call(s.routes, Method.GET, "/api/home", p.email).map(r => p.email -> json[Home](r._2)))
          first      = homes.map((e, h) => e -> h.exchanges.head.draws.head.recipient.get.name).toMap
          view      <- call(s.routes, Method.GET, s"/api/exchanges/$id", Organizer).map(r => json[Organizer](r._2))
          // With four people in two households there are four possible draws; last year's rules one
          // out per giver, which leaves exactly one: everyone gets the other person.
          nextYear  <- call(s.routes, Method.POST, s"/api/exchanges/$id/draws", Organizer, StartDraw(Year + 1, "hr", "Cousins").toJson)
          homes2    <- ZIO.foreach(people)(p => call(s.routes, Method.GET, "/api/home", p.email).map(r => p.email -> json[Home](r._2)))
          second     = homes2.map((e, h) => e -> h.exchanges.head.draws.find(_.year == Year + 1).get.recipient.get.name).toMap
          // Never-pairs are hard rules: ruling out both of Ana's possible people leaves her nobody.
          rule      <- call(s.routes, Method.PUT, s"/api/exchanges/$id/never-pairs", Organizer,
                         SaveNeverPairs(List(NeverPair("ana@example.com", "dee@example.com"), NeverPair("ana@example.com", "eli@example.com"))).toJson)
          practice  <- call(s.routes, Method.POST, s"/api/exchanges/$id/practice", Organizer, Practice("hr").toJson)
          strangers <- call(s.routes, Method.PUT, s"/api/exchanges/$id/never-pairs", Organizer, SaveNeverPairs(List(NeverPair("ana@example.com", "who@example.com"))).toJson)
          viewAfter <- call(s.routes, Method.GET, s"/api/exchanges/$id", Organizer)
        yield assertTrue(
          view.lastYear.isEmpty,
          nextYear._1 == Status.Ok,
          people.forall(p => first(p.email) != second(p.email)),
          rule._1 == Status.Ok,
          practice._1 == Status.BadRequest, practice._2.contains("Ana has nobody left to draw"),
          strangers._1 == Status.BadRequest,
          json[Organizer](viewAfter._2).neverPairs.size == 2,
          !viewAfter._2.contains("recipient"),
        )
      })
    },
    test("everyone in the exchange sees this year's season; someone not in the draw learns that, not 'not drawn yet'") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (id, _)   <- drawn(s)
          ana       <- call(s.routes, Method.GET, "/api/home", "ana@example.com").map(r => json[Home](r._2))
          organizer <- call(s.routes, Method.GET, "/api/home", Organizer).map(r => json[Home](r._2))
          view      <- call(s.routes, Method.GET, s"/api/exchanges/$id", Organizer).map(r => json[Organizer](r._2))
        yield
          val season = ana.exchanges.head.seasons.head
          assertTrue(
            season.year == Year, season.active, season.youreIn, season.endsOn == s"$Year-12-25",
            ana.exchanges.head.draws.head.season.contains(season),
            organizer.exchanges.head.draws.isEmpty, organizer.exchanges.head.seasons.map(_.youreIn) == List(false),
            view.draws.head.season.exists(_.active),
          )
      })
    },
    test("after Christmas a year is kept as it was: no wishes, gifts or reminders") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (id, _)   <- drawn(s)
          exchange   = java.util.UUID.fromString(id)
          pairs     <- ZIO.fromEither(Draw(people)).mapError(Exception(_))
          lastYear  <- s.store.saveDraw(exchange, Year - 1, "hr", "$50", Organizer, pairs)
          past       = lastYear.toString
          wish      <- call(s.routes, Method.PUT, s"/api/draws/$past/wishes", "ana@example.com", SaveWishes("too late").toJson)
          buy       <- call(s.routes, Method.PUT, s"/api/draws/$past/bought", pairs.head.giver.email, SaveBought(true).toJson)
          remind    <- call(s.routes, Method.POST, s"/api/draws/$past/remind", Organizer, Remind(true).toJson)
          home      <- call(s.routes, Method.GET, "/api/home", "ana@example.com").map(r => json[Home](r._2))
        yield assertTrue(
          wish._1 == Status.Conflict, wish._2.contains("ended on Christmas Day"), buy._1 == Status.Conflict, remind._1 == Status.Conflict,
          home.exchanges.head.seasons.map(s => s.year -> s.active) == List(Year -> true, (Year - 1) -> false),
        )
      })
    },
    test("an organizer moves someone to another address, draw and wishes included; the people list won't silently drop them") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (id, draw) <- drawn(s)
          _          <- call(s.routes, Method.PUT, s"/api/draws/$draw/wishes", "ana@example.com", SaveWishes("Socks").toJson)
          before     <- call(s.routes, Method.GET, "/api/home", "ana@example.com").map(r => json[Home](r._2))
          dropped    <- call(s.routes, Method.PUT, s"/api/exchanges/$id/members", Organizer,
                          SaveMembers(people.filterNot(_.name == "Ana").map(p => s"${p.name}, ${p.email}, ${p.household}").mkString("\n")).toJson)
          stranger   <- call(s.routes, Method.PUT, s"/api/exchanges/$id/email", "ana@example.com", ChangeEmail("ana@example.com", "ana@work.example.com").toJson)
          taken      <- call(s.routes, Method.PUT, s"/api/exchanges/$id/email", Organizer, ChangeEmail("ana@example.com", "ben@example.com").toJson)
          moved      <- call(s.routes, Method.PUT, s"/api/exchanges/$id/email", Organizer, ChangeEmail("ana@example.com", "Ana@Work.example.com").toJson)
          oldHome    <- call(s.routes, Method.GET, "/api/home", "ana@example.com").map(r => json[Home](r._2))
          newHome    <- call(s.routes, Method.GET, "/api/home", "ana@work.example.com").map(r => json[Home](r._2))
          view       <- call(s.routes, Method.GET, s"/api/exchanges/$id", Organizer).map(r => json[Organizer](r._2))
          // Whoever gives to Ana still sees her list.
          giverSees  <- ZIO.foreach(people.filter(_.name != "Ana"))(p => call(s.routes, Method.GET, "/api/home", p.email).map(r => json[Home](r._2)))
        yield
          val was = before.exchanges.head.draws.head
          val now = newHome.exchanges.head.draws.head
          assertTrue(
            json[MembersSaved](dropped._2).problems.exists(_.contains("Ana (ana@example.com) is in the")),
            stranger._1 == Status.NotFound, taken._1 == Status.Conflict, moved._1 == Status.Ok,
            oldHome.exchanges.isEmpty,
            now.recipient == was.recipient, now.myWishes.contains("Socks"),
            view.members.exists(m => m.name == "Ana" && m.email == "ana@work.example.com"),
            giverSees.exists(_.exchanges.head.draws.head.recipient.exists(r => r.name == "Ana" && r.wishes.contains("Socks"))),
          )
      })
    },
    test("the organizer fills in someone's wish list; their Santa sees it and is told; nobody else may") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (id, draw) <- drawn(s)
          _          <- letters(s, people.size)
          ben        <- call(s.routes, Method.PUT, s"/api/draws/$draw/wishes-for", "ben@example.com", WishesFor("dee@example.com", "Nope").toJson)
          saved      <- call(s.routes, Method.PUT, s"/api/draws/$draw/wishes-for", Organizer, WishesFor("Dee@example.com", "A kite\nGood tea").toJson)
          _          <- ZIO.sleep(300.millis)
          dee        <- call(s.routes, Method.GET, "/api/home", "dee@example.com").map(r => json[Home](r._2))
          homes      <- ZIO.foreach(people)(p => call(s.routes, Method.GET, "/api/home", p.email).map(r => p.email -> json[Home](r._2)))
          view       <- call(s.routes, Method.GET, s"/api/exchanges/$id", Organizer).map(r => json[Organizer](r._2))
          mail       <- s.mail.sent.get
        yield
          val deesSanta = homes.collect { case (e, h) if h.exchanges.head.draws.head.recipient.exists(_.name == "Dee") => e }
          assertTrue(
            ben._1 == Status.NotFound, saved._1 == Status.Ok,
            dee.exchanges.head.draws.head.myWishes.contains("A kite\nGood tea"),
            homes.exists(_._2.exchanges.head.draws.head.recipient.exists(r => r.name == "Dee" && r.wishes.contains("A kite\nGood tea"))),
            mail.drop(people.size).filter(_._2.contains("Dee's wish list is in")).map(_._1) == deesSanta,
            view.draws.head.people.find(_.name == "Dee").exists(p => p.hasWishes && p.wishes.contains("A kite\nGood tea")),
          )
      })
    } @@ TestAspect.withLiveClock,
    test("everyone in the exchange sees the progress board: names and marks, no emails, wish lists or pairings") {
      ZIO.scoped(setup.flatMap { s =>
        for
          (_, draw) <- drawn(s)
          _         <- letters(s, people.size)
          _         <- call(s.routes, Method.PUT, s"/api/draws/$draw/wishes", "ana@example.com", SaveWishes("Secret socks").toJson)
          _         <- call(s.routes, Method.PUT, s"/api/draws/$draw/bought", "ben@example.com", SaveBought(true).toJson)
          raw       <- call(s.routes, Method.GET, "/api/home", "eli@example.com")
          stranger  <- call(s.routes, Method.GET, "/api/home", "stranger@example.com").map(r => json[Home](r._2))
        yield
          val board = json[Home](raw._2).exchanges.head.board.get
          assertTrue(
            board.people.map(_.name).sorted == people.map(_.name).sorted,
            board.people.find(_.name == "Ana").exists(_.hasWishes), board.people.find(_.name == "Ben").exists(_.bought),
            board.people.forall(p => p.email.isEmpty && p.wishes.isEmpty), board.id.isEmpty,
            !raw._2.contains("Secret socks") || json[Home](raw._2).exchanges.head.draws.head.recipient.exists(_.name == "Ana"),
            people.filter(_.email != "eli@example.com").forall(p => !raw._2.contains(p.email)),
            stranger.exchanges.isEmpty,
          )
      })
    } @@ TestAspect.withLiveClock,
    test("email sign-in links: Santa vouches for people in an exchange, not for strangers") {
      ZIO.scoped(setup.flatMap { s =>
        for
          _        <- drawn(s)
          member   <- SantaApp.welcomesByEmail("Ana@Example.com", "/")
          org      <- SantaApp.welcomesByEmail(Organizer, "/organize/x")
          stranger <- SantaApp.welcomesByEmail("stranger@example.com", "/")
        yield assertTrue(member, org, !stranger)
      })
    },
    test("saving the same list does nothing; the first list and later changes email the Santa, at most hourly") {
      ZIO.scoped(setup.flatMap { s =>
        def told(subject: String) = s.mail.sent.get.map(_.count(_._2.contains(subject)))
        for
          (_, d)    <- drawn(s)
          _         <- letters(s, people.size)
          put        = (text: String) => call(s.routes, Method.PUT, s"/api/draws/$d/wishes", "ana@example.com", SaveWishes(text).toJson).map(r => json[WishesSaved](r._2))
          emptySame <- put("   ")
          first     <- put("Socks")
          same      <- put("  Socks \n")
          soon      <- put("Socks, warm ones")
          // An hour later (as far as the database can tell), a change emails again.
          _         <- ZIO.attemptBlocking { val c = s.ds.getConnection; try c.createStatement().executeUpdate("UPDATE assignments SET wishes_told_at = now() - interval '2 hours'") finally c.close() }
          later     <- put("Socks, warm ones, size 10")
          _         <- ZIO.sleep(300.millis)
          inMail    <- told("wish list is in")
          updMail   <- told("updated their wish list")
          home      <- call(s.routes, Method.GET, "/api/home", "ana@example.com").map(r => json[Home](r._2))
        yield assertTrue(
          emptySame == WishesSaved(false, false),
          first == WishesSaved(true, true),
          same == WishesSaved(false, false),
          soon == WishesSaved(true, false),
          later == WishesSaved(true, true),
          inMail == 1, updMail == 1,
          home.exchanges.head.draws.head.myWishes.contains("Socks, warm ones, size 10"),
        )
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
