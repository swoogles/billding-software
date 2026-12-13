package com.billding.dance

import com.billding.platform.testkit.Calls.call
import java.nio.charset.StandardCharsets.UTF_8
import zio.http.*
import zio.test.*

object CalendarFileSpec extends ZIOSpecDefault:
  private def uids(body: String): List[String] = body.linesIterator.filter(_.startsWith("UID:")).toList

  def spec = suite("Dance calendar")(
    test("public feeds include the selected rehearsals and all shared events exactly once") {
      def feed(ids: String*) = call(CalendarFile.routes, Method.GET, CalendarFeed.forPieces(ids.toSet).get.path)
      for
        uprising <- feed(Butte.Uprising)
        disco    <- feed(Butte.Disco)
        both     <- feed(Butte.Uprising, Butte.Disco)
        single   <- call(CalendarFile.routes, Method.GET, "/calendar/matinee.ics")
      yield
        val combined = uids(both._2)
        val shared = uids(uprising._2).toSet.intersect(uids(disco._2).toSet)
        assertTrue(
          List(uprising, disco, both).forall(_._1 == Status.Ok),
          uprising._2.contains("SUMMARY:Uprising rehearsal"), !uprising._2.contains("SUMMARY:Roller Disco rehearsal"),
          disco._2.contains("SUMMARY:Roller Disco rehearsal"), !disco._2.contains("SUMMARY:Uprising rehearsal"),
          shared.size == Butte.events.count(_.pieces.isEmpty),
          shared.contains(uids(single._2).head),
          combined.size == Butte.events.size,
          combined.distinct == combined,
          combined.toSet == (uids(uprising._2) ++ uids(disco._2)).toSet,
          both._2.contains("X-WR-CALNAME:Move the Butte — Uprising + Roller Disco"),
          both._2.linesIterator.count(_ == "BEGIN:VCALENDAR") == 1,
          both._2.linesIterator.count(_ == "END:VEVENT") == combined.size,
          both._2.endsWith("END:VCALENDAR\r\n"),
        )
    },
    test("feed links stay stable and reject invalid pieces") {
      val both = CalendarFeed.forPieces(Set(Butte.Disco, Butte.Uprising)).get
      for
        first   <- call(CalendarFile.routes, Method.GET, both.path)
        again   <- call(CalendarFile.routes, Method.GET, both.path)
        unknown <- call(CalendarFile.routes, Method.GET, "/calendar/feeds/uprising_unknown.ics")
        empty   <- call(CalendarFile.routes, Method.GET, "/calendar/feeds/.ics")
      yield assertTrue(
        first._1 == Status.Ok, first == again,
        unknown._1 == Status.NotFound, empty._1 == Status.NotFound,
        CalendarFeed.forPieces(Set.empty).isEmpty,
        CalendarFeed.fromFile("uprising_uprising.ics").isEmpty,
        CalendarFeed.fromFile("uprising").isEmpty,
      )
    },
    test("a visitor gets a single rehearsal with Mountain times converted to UTC") {
      for
        result <- call(CalendarFile.routes, Method.GET, "/calendar/uprising-2026-12-13.ics")
        missing <- call(CalendarFile.routes, Method.GET, "/calendar/unknown.ics")
      yield assertTrue(
        result._1 == Status.Ok,
        result._2.contains("DTSTART:20261214T003000Z\r\nDTEND:20261214T014500Z"),
        result._2.contains("SUMMARY:Uprising rehearsal"),
        result._2.contains("LOCATION:Gunnison Arts Center\\, Gunnison\\, CO"),
        missing._1 == Status.NotFound,
      )
    },
    test("stage day stays all-day, shows are calls, and folded notes round-trip") {
      val files = Butte.events.map(e => e.id -> CalendarFile.render(CalendarEntry(e))).toMap
      val stage = files("stage-day")
      assertTrue(
        stage.contains("DTSTART;VALUE=DATE:20270214\r\nDTEND;VALUE=DATE:20270215"),
        stage.replace("\r\n ", "").contains("20–30 minute slot\\; times announced January 29."),
        files("matinee").contains("SUMMARY:Matinee call"),
        files("finale").contains("DTSTART:20270221T013000Z"),
        files.values.forall(_.split("\r\n").forall(_.getBytes(UTF_8).length <= 75)),
        files.values.flatMap(_.linesIterator.find(_.startsWith("UID:"))).toSet.size == Butte.events.size,
      )
    },
  )
