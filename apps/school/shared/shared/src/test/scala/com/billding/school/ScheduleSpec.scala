package com.billding.school

import zio.test.*

object ScheduleSpec extends ZIOSpecDefault:
  private def lunch(d: String, items: String*) = LunchDay(d, items = items.toList)
  private def off(d: String)                   = LunchDay(d, noSchool = true)

  def spec = suite("Schedule")(
    test("calendar math agrees with known dates") {
      assertTrue(
        Schedule.weekday("2026-12-07") == 0, // a Monday
        Schedule.weekday("2026-12-25") == 4,
        Schedule.fromEpochDay(Schedule.epochDay("2027-03-01")) == "2027-03-01",
        Schedule.epochDay("1970-01-01") == 0L,
        Schedule.nextMonth("2026-12") == "2027-01",
      )
    },
    test("drops the past, labels weeks and days, folds no-school runs across weekends") {
      val days = List(
        lunch("2026-12-07", "Pulled Pork"), lunch("2026-12-08", "Corn Dogs"), lunch("2026-12-09", "PB&J"),
        lunch("2026-12-14", "Chili"), lunch("2026-12-18", "Breadsticks"),
        off("2026-12-21"), off("2026-12-22"), off("2026-12-23"), off("2026-12-24"), off("2026-12-25"),
        off("2026-12-28"), off("2026-12-29"), off("2026-12-30"), off("2026-12-31"),
        lunch("2027-01-04", "Pizza"), lunch("2027-01-13", "Tacos"),
      )
      val rows = Schedule.rows(days, today = "2026-12-08")
      assertTrue(
        rows == List(
          Schedule.Week("This week"),
          Schedule.SchoolDay(days(1), "Tue 8", Some("Today")),
          Schedule.SchoolDay(days(2), "Wed 9", Some("Tomorrow")),
          Schedule.Week("Next week"),
          Schedule.SchoolDay(days(3), "Mon 14", None),
          Schedule.SchoolDay(days(4), "Fri 18", None),
          Schedule.NoSchool("Dec 21 – Dec 31: no school", None),
          Schedule.Week("Week of Jan 4"),
          Schedule.SchoolDay(days(14), "Mon 4", None),
          Schedule.Week("Week of Jan 11"),
          Schedule.SchoolDay(days(15), "Wed 13", None),
        )
      )
    },
    test("a lone day off reads as its weekday") {
      val rows = Schedule.rows(List(lunch("2027-01-14", "Soup"), off("2027-01-15"), lunch("2027-01-18", "Pasta")), "2027-01-14")
      assertTrue(rows(2) == Schedule.NoSchool("Fri, Jan 15: no school", None))
    },
  )
