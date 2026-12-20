package com.billding.dance

import zio.json.*
import zio.test.*

object BlockingSpec extends ZIOSpecDefault:
  private val stage = StageSize(7, 5, 2)
  private val teams = Map("X" -> List(1), "O" -> List(2))
  private def at(u1: Double, u2: Double, counts: Int = 4) = SectionSpots(Map("1" -> List(u1, 0), "2" -> List(u2, 1)), counts)
  // 120 bpm: a count is half a second.
  private val sheet = CueSheet(List(Cue("a", "Intro", 0), Cue("b", "Verse", 10), Cue("c", "Chorus", 20), Cue("d", "End", 30)), bpm = 120)

  def spec = suite("Formations by section")(
    test("each section's formation is reached its counts after the section starts; empty ones are skipped") {
      val b = Blocking(stage, teams, Map("a" -> at(0, 0), "b" -> at(4, -4, counts = 4), "d" -> at(-2, 2, counts = 8)))
      val p = b.plan(sheet).get
      assertTrue(
        p.formations.map(_.name) == List("Intro", "Verse", "End"),
        p.at(9.9).spots("1") == (0.0, 0.0),
        p.at(11).spots("1") == (2.0, 0.0), // halfway through 4 counts = 2 s
        p.at(12).spots("1") == (4.0, 0.0),
        p.at(29).spots("1") == (4.0, 0.0), // Chorus is empty: they hold Verse
        p.at(32).spots("2") == (-1.0, 1.0),
        p.at(35).spots("2") == (2.0, 1.0),
      )
    },
    test("a walk longer than its section is cut short so it arrives in time") {
      val tight = CueSheet(List(Cue("a", "A", 0), Cue("b", "B", 10), Cue("c", "C", 11)), bpm = 120)
      val p = Blocking(stage, teams, Map("a" -> at(0, 0), "b" -> at(4, 0, counts = 16), "c" -> at(0, 0, counts = 2))).plan(tight).get
      assertTrue(p.at(11).spots("1") == (4.0, 0.0), p.at(12).spots("1") == (0.0, 0.0))
    },
    test("sub-formations play partway through their section, under the section's name") {
      // Verse at 10 s: its own formation, then b 8 counts (4 s) in, walking 2 counts (1 s).
      val verse = at(4, 0).copy(subs = List(Sub(8, Map("1" -> List(-4, 0), "2" -> List(0, 1)), 2)))
      val p = Blocking(stage, teams, Map("a" -> at(0, 0), "b" -> verse)).plan(sheet).get
      assertTrue(
        p.formations.map(_.name) == List("Intro", "Verse", "Verse"),
        p.at(13.9).spots("1") == (4.0, 0.0),
        p.at(14.5).spots("1") == (0.0, 0.0),
        p.at(15).spots("1") == (-4.0, 0.0),
      )
    },
    test("a sub-formation past the next section's start is left out; parts edit in order") {
      val late = at(4, 0).copy(subs = List(Sub(40, at(1, 1).spots), Sub(4, at(2, 2).spots)))
      val p = Blocking(stage, teams, Map("b" -> late)).plan(sheet).get
      val edited = late.withPart(1, late.part(1).moved(List("1"), 0.5, 0), at = Some(50))
      assertTrue(
        p.formations.size == 2,
        late.parts.map(_.at) == Vector(0, 4, 40),
        edited.parts.map(_.at) == Vector(0, 40, 50), edited.parts(2).spots("1") == List(2.5, 0.0),
        late.withoutPart(1).parts.map(_.at) == Vector(0, 40),
        late.last.spot("1") == (1.0, 0.0),
        Blocking.sectionProblems(Blocking(stage, teams), late.copy(subs = List(Sub(4, at(0, 0).spots), Sub(4, at(1, 0).spots)))).nonEmpty,
      )
    },
    test("nothing to play until a section has a formation") {
      assertTrue(Blocking(stage, teams).plan(sheet).isEmpty)
    },
    test("mirror, swap and move keep the dancers they don't touch") {
      val s = at(3, -1)
      assertTrue(
        s.mirrored(List("1")).spot("1") == (-3.0, 0.0), s.mirrored(List("1")).spot("2") == (-1.0, 1.0),
        s.swapped("1", "2").spot("1") == (-1.0, 1.0),
        s.moved(List("2"), 0.5, -0.5).spot("2") == (-0.5, 0.5), s.moved(List("2"), 0.5, -0.5).spot("1") == (3.0, 0.0),
      )
    },
    test("an uploaded plan fills every section; a new roster fills the first") {
      val up = StagePlan(stage, teams, List(Formation("One", 15, 0, Map("1" -> List(1, 1), "2" -> List(2, 2))),
        Formation("Two", 30, 0, Map("1" -> List(-1, -1), "2" -> List(-2, -2)))))
      val from = Blocking.from(up, sheet)
      val fresh = Blocking.start(stage, List("X" -> 12, "O" -> 6), sheet.cues.headOption)
      assertTrue(
        from.sections.keySet == Set("a", "b", "c", "d"),
        from.sections("b").spot("1") == (1.0, 1.0), from.sections("c").spot("1") == (-1.0, -1.0),
        fresh.dancers.size == 18, fresh.sections.keySet == Set("a"),
        fresh.sections("a").spots.values.map(_.toList).toSet.size == 18,
        Blocking.problems(fresh).isEmpty,
      )
    },
    test("a roster takes one to five named groups, numbered on in order, each with its own colour slot") {
      val one   = Blocking.start(stage, List("Skaters" -> 9), None)
      val three = Blocking.start(stage, List("C" -> 2, "A" -> 3, "B" -> 4), sheet.cues.headOption)
      val six   = Blocking.start(stage, List("A" -> 1, "B" -> 1, "C" -> 1, "D" -> 1, "E" -> 1, "F" -> 1), None)
      assertTrue(
        one.teams == Map("Skaters" -> (1 to 9).toList), Blocking.problems(one).isEmpty,
        three.teams("C") == List(1, 2), three.teams("A") == List(3, 4, 5), three.teams("B") == List(6, 7, 8, 9),
        Groups.order(three.teams) == List("C", "A", "B"), Groups.index(three.teams)("B") == 2,
        Blocking.problems(three).isEmpty, three.sections("a").spots.size == 9,
        Blocking.problems(six).exists(_.contains("groups")),
        Blocking.problems(Blocking.start(stage, List(" " -> 2), None)).exists(_.contains("name")),
        Groups.nextName(List("A", "b")) == "C",
      )
    },
    test("a moment in the song finds its section and the formation up then") {
      // Sections a 0s, b 10s, c 20s, d 30s at 120 bpm; b has formations at its start and 8 counts (4 s) in.
      val b = Blocking(stage, teams, Map("b" -> at(0, 0).copy(subs = List(Sub(8, at(1, 1).spots)))))
      assertTrue(
        b.whereAt(sheet, -1).isEmpty, b.whereAt(sheet, 5).contains((0, 0)),
        b.whereAt(sheet, 12).contains((1, 0)), b.whereAt(sheet, 14).contains((1, 1)), b.whereAt(sheet, 19.9).contains((1, 1)),
        b.whereAt(sheet, 25).contains((2, 0)), b.whereAt(sheet, 99).contains((3, 0)),
      )
    },
    test("the grid puts everyone in number order, 1 at the back left, apart and on the stage") {
      val roster = (1 to 18).map(_.toString).toList.reverse
      val g      = Blocking.grid(stage, roster)
      val b      = Blocking.start(stage, List("X" -> 12, "O" -> 6), None)
      val big    = Blocking.grid(StageSize(1, 1, 0), (1 to 60).map(_.toString).toList)
      val pts    = g.values.map(p => (p(0), p(1))).toList
      val gaps   = for (a, i) <- pts.zipWithIndex; (c, j) <- pts.zipWithIndex if i < j yield math.hypot(a._1 - c._1, a._2 - c._2)
      assertTrue(
        g.keySet == roster.toSet, pts.distinct.size == 18, gaps.min >= 1.0,
        g("1")(1) == g.values.map(_(1)).min, g("1")(0) == g.values.map(_(0)).min, g("2")(0) > g("1")(0),
        g("18")(1) == g.values.map(_(1)).max,
        Blocking.sectionProblems(b, SectionSpots(Blocking.grid(stage, b.dancers))).isEmpty,
        big.values.map(_.toList).toSet.size == 60, Blocking.sectionProblems(Blocking.start(StageSize(1, 1, 0), List("X" -> 40, "O" -> 20), None),
          SectionSpots(big)).isEmpty,
      )
    },
    test("a section that leaves someone out, or puts them off the stage, is refused") {
      val b = Blocking(stage, teams)
      assertTrue(
        Blocking.sectionProblems(b, SectionSpots(Map("1" -> List(0, 0)))).nonEmpty,
        Blocking.sectionProblems(b, at(0, 40)).nonEmpty,
        Blocking.sectionProblems(b, at(8.5, 0)).isEmpty, // in the wings is fine
        Blocking.sectionProblems(b, at(0, 0)).isEmpty,
      )
    },
    test("dancers' names ride along to the stage map, and old saves without names still read") {
      val b = Blocking(stage, teams, Map("a" -> at(0, 0)), names = Map("2" -> "Maya"))
      val p = b.plan(sheet).get
      val old = """{"stage":{"half_width":7,"half_depth":5,"wing":2},"teams":{"X":[1]},"sections":{}}""".fromJson[Blocking]
      assertTrue(
        p.nameOf("2").contains("Maya"), p.nameOf("1").isEmpty,
        p.choice("2") == "Maya · O1 (#2)", p.choice("1") == "X1 (#1)",
        old.map(_.names) == Right(Map.empty),
        Blocking.tidyNames(b, Map("1" -> "  Sam ", "2" -> " ", "9" -> "Nobody")) == Map("1" -> "Sam"),
        Blocking.nameProblems(b, Map("9" -> "Nobody")).nonEmpty,
        Blocking.nameProblems(b, Map("1" -> "x" * 25)).nonEmpty,
        Blocking.problems(b).isEmpty,
      )
    },
    test("moving a sub-formation's start moves the ones after it too, keeping their order") {
      val none = Map.empty[String, List[Double]]
      val s    = SectionSpots(none, 4, List(Sub(4, Map("1" -> List(1, 0))), Sub(8, Map("1" -> List(2, 0))), Sub(12, Map("1" -> List(3, 0)))))
      def ats(x: SectionSpots) = x.parts.map(_.at).toList
      def who(x: SectionSpots) = x.parts.drop(1).map(_.spots("1").head).toList
      assertTrue(
        ats(s.shifted(1, 10, 32)) == List(0, 10, 14, 18), who(s.shifted(1, 10, 32)) == List(1.0, 2.0, 3.0),
        ats(s.shifted(2, 6, 32)) == List(0, 4, 6, 10),    // earlier: the ones after come along
        ats(s.shifted(2, 3, 32)) == List(0, 2, 3, 7),     // past the one before: it's pushed back a count
        ats(s.shifted(1, 14, 16)) == List(0, 13, 14, 15), // the end bunches up instead of spilling over
        ats(s.shifted(3, 1, 32)) == List(0, 1, 2, 3),     // never before the section's own formation
        SectionSpots.startRange(4, 1, 16) == (1, 13),
      )
    },
  )
