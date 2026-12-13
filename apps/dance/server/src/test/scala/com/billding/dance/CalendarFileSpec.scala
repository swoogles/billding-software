package com.billding.dance

import com.billding.platform.testkit.Calls.call
import java.nio.charset.StandardCharsets.UTF_8
import zio.http.*
import zio.test.*

object CalendarFileSpec extends ZIOSpecDefault:
  def spec = suite("Dance calendar")(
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
