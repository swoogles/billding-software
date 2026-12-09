package com.billding.santa

import zio.test.*

object DrawSpec extends ZIOSpecDefault:
  private def person(name: String, household: String) = Member(name, s"${name.toLowerCase}@example.com", household)

  private val group = List(
    person("Ana", "A"), person("Ben", "A"), person("Cal", "A"),
    person("Dee", "B"), person("Eli", "B"), person("Fay", "B"),
    person("Gus", "C"),
  )

  def spec = suite("Draw")(
    test("every draw is valid: each gives once, receives once, never within their household") {
      check(Gen.long) { seed =>
        val pairs = Draw(group, random = scala.util.Random(seed)).toOption.get
        assertTrue(
          pairs.map(_.giver).toSet == group.toSet,
          pairs.map(_.receiver).toSet == group.toSet,
          pairs.size == group.size,
          pairs.forall(p => p.giver.household != p.receiver.household),
        )
      }
    } @@ TestAspect.samples(200),
    test("an impossible group is refused at once, saying why") {
      val lopsided = person("Solo", "Z") :: group.filter(_.household == "A")
      assertTrue(Draw(lopsided).left.exists(_.contains("one household has 3 of the 4")))
    },
    test("pairs to avoid (last year's, never-pairs) never come up") {
      val avoid = Set(("ana@example.com", "dee@example.com"), ("dee@example.com", "gus@example.com"), ("gus@example.com", "ana@example.com"))
      check(Gen.long) { seed =>
        val pairs = Draw(group, avoid, scala.util.Random(seed)).toOption.get
        assertTrue(pairs.forall(p => !avoid((p.giver.email, p.receiver.email))))
      }
    } @@ TestAspect.samples(200),
    test("rules that leave someone with nobody to draw are refused, naming them") {
      val gus   = group.find(_.name == "Gus").get
      val avoid = group.filter(_ != gus).map(p => (gus.email, p.email)).toSet
      assertTrue(Draw(group, avoid).left.exists(_.contains("Gus has nobody left to draw")))
    },
    test("too few people, or someone listed twice, is refused") {
      assertTrue(
        Draw(List(person("Ana", "A"))).isLeft,
        Draw(List(person("Ana", "A"), person("Ana", "B"), person("Ben", "C"))).left.exists(_.contains("twice")),
      )
    },
  )

object MembersSpec extends ZIOSpecDefault:
  def spec = suite("Members.parse")(
    test("reads name, email, household lines, lowercasing emails and skipping blank lines") {
      val (people, problems) = Members.parse("Ana, Ana@Example.com, A\n\n  Ben,ben@example.com,B  \n")
      assertTrue(
        problems.isEmpty,
        people == List(Member("Ana", "ana@example.com", "A"), Member("Ben", "ben@example.com", "B")),
      )
    },
    test("names each bad line by number without repeating its contents") {
      val (people, problems) = Members.parse("Ana, ana@example.com, A\nBen, not-an-email, B\nCal, cal@example.com\nana, ANA@example.com, C")
      assertTrue(
        people.map(_.name) == List("Ana"),
        problems.exists(_.startsWith("Line 2: the email")),
        problems.exists(_.startsWith("Line 3: expected")),
        problems.exists(_.contains("listed 2 times")),
        !problems.exists(_.contains("not-an-email")),
      )
    },
  )

object LettersSpec extends ZIOSpecDefault:
  def spec = suite("Letters")(
    test("every letter names both people, uses the budget, and links the app") {
      assertTrue(Letters.all.forall { t =>
        val text = Letters.render(t.id, "Giver", "Receiver", "$75", "https://santa.example.com")
        text.contains("Giver") && text.contains("Receiver") && text.contains("https://santa.example.com") &&
        (t.id == "kids" || text.contains("$75")) && !text.contains("$200")
      })
    },
    test("with no budget, no letter mentions an amount") {
      assertTrue(Letters.all.forall(t => !Letters.render(t.id, "G", "R", "", "https://x").contains("$")))
    },
  )

object SeasonsSpec extends ZIOSpecDefault:
  private val drawn = java.time.Instant.parse("2026-12-02T20:53:00Z")
  private def on(day: Int) = java.time.LocalDate.of(2026, 12, day)

  def spec = suite("Seasons")(
    test("a season starts the day names are drawn (Mountain time) and runs through Christmas Day") {
      val s = Seasons.of(2026, drawn, on(9))
      assertTrue(s.startedOn == "2026-12-02", s.endsOn == "2026-12-25", s.daysLeft == 16, s.active,
        Seasons.of(2026, drawn, on(25)).active, Seasons.of(2026, drawn, on(25)).daysLeft == 0,
        !Seasons.of(2026, drawn, on(26)).active, Seasons.ended(2025, on(9)))
    },
  )
