package com.billding.santa

import java.time.{Instant, LocalDate}
import java.time.temporal.ChronoUnit

/** A year's Secret Santa runs from the day names are drawn to the end of Christmas Day, on
  * Mountain time. After that the year is kept as it was: wishes, gifts and reminders close.
  */
object Seasons:
  def christmas(year: Int): LocalDate = LocalDate.of(year, 12, 25)

  def ended(year: Int, today: LocalDate): Boolean = today.isAfter(christmas(year))

  def of(year: Int, drawnAt: Instant, today: LocalDate): Season =
    Season(
      year      = year,
      startedOn = drawnAt.atZone(SantaApp.Zone).toLocalDate.toString,
      endsOn    = christmas(year).toString,
      daysLeft  = math.max(0, ChronoUnit.DAYS.between(today, christmas(year))).toInt,
      active    = !ended(year, today),
    )
