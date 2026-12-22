package com.billding.platform.text

import zio.test.*

import java.time.{LocalDate, ZonedDateTime}

object DatesSpec extends ZIOSpecDefault:
  def spec = suite("Dates")(
    test("days, months and times in words") {
      val christmas = LocalDate.parse("2026-12-25")
      val evening   = ZonedDateTime.parse("2026-12-25T17:30:00-07:00[America/Denver]")
      assertTrue(
        Dates.full(christmas) == "Friday, December 25",
        Dates.weekday(christmas) == "Friday, Dec 25",
        Dates.day(evening) == "Fri, Dec 25",
        Dates.month(christmas) == "December 2026",
        Dates.time(evening) == "5:30 PM",
      )
    },
  )
