package com.billding.platform.client

import zio.test.*

object DeviceSpec extends ZIOSpecDefault:
  private val denver = Dates(Some("America/Denver"))
  private def ms(iso: String) = Dates.ms(iso)

  def spec = suite("Dates, Later and Photo")(
    test("days and times are the place's, whatever the phone's zone") {
      val lateFriday = ms("2026-12-12T05:30:00Z") // 10:30 PM Friday in Denver
      assertTrue(
        denver.key(lateFriday) == "2026-12-11",
        denver.day(lateFriday) == "Fri, Dec 11",
        denver.month(lateFriday) == "December 2026",
        denver.time(lateFriday) == "10:30 PM",
        denver.time(ms("2026-12-12T00:00:00Z")) == "5 PM",
      )
    },
    test("today, tomorrow, then the day, across a clock change") {
      val now = ms("2026-10-31T18:00:00Z")
      assertTrue(
        denver.relative(now, ms("2026-11-01T03:00:00Z")) == "Today",
        denver.relative(now, ms("2026-11-02T04:00:00Z")) == "Tomorrow",
        denver.relative(now, ms("2026-11-02T18:00:00Z")) == "Mon, Nov 2",
      )
    },
    test("a range says AM or PM once when both ends share it") {
      assertTrue(
        denver.range(ms("2026-12-12T00:30:00Z"), ms("2026-12-12T01:45:00Z")) == "5:30–6:45 PM",
        denver.range(ms("2026-12-11T18:00:00Z"), ms("2026-12-11T20:00:00Z")) == "11 AM–1 PM",
      )
    },
    test("ages") {
      assertTrue(
        Dates.age("2024-03-15", "2026-07-20T12:00:00") == "2 years, 4 months old",
        Dates.age("2024-03-15", "2026-07-14T12:00:00") == "2 years, 3 months old",
        Dates.age("2024-03-15", "2025-03-15T12:00:00") == "1 year old",
        Dates.age("2024-03-15", "2024-04-15T12:00:00") == "1 month old",
        Dates.age("2024-03-15", "2024-03-14T12:00:00") == "before they were born",
      )
    },
    test("Later keeps only the newest work, and does it once") {
      var done  = List.empty[Int]
      val later = Later(60000)
      later { done ::= 1 }
      later { done ::= 2 }
      val before = (later.waiting, done)
      later.flush()
      later.flush()
      assertTrue(before == (true, Nil), done == List(2), !later.waiting)
    },
    test("a photo is only ever made smaller") {
      assertTrue(
        Photo.fit(4000, 3000, 2000) == (2000, 1500),
        Photo.fit(3000, 4000, 1600) == (1200, 1600),
        Photo.fit(640, 480, 2000) == (640, 480),
        Photo.fit(10000, 1, 1000) == (1000, 1),
      )
    },
  )
