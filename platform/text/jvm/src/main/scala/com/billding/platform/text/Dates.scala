package com.billding.platform.text

import java.time.format.DateTimeFormatter
import java.time.temporal.TemporalAccessor
import java.util.Locale

/** Dates and times in words on the server, the way Americans write them: a date or a time with a
  * zone, in whatever zone it's in. (platform/client's `Dates` is the browser's.)
  */
object Dates:
  /** "Friday, December 25" */
  def full(at: TemporalAccessor): String = FullDay.format(at)
  /** "Friday, Dec 25" */
  def weekday(at: TemporalAccessor): String = Weekday.format(at)
  /** "Fri, Dec 25" */
  def day(at: TemporalAccessor): String = Day.format(at)
  /** "December 2026" */
  def month(at: TemporalAccessor): String = Month.format(at)
  /** "5:30 PM" */
  def time(at: TemporalAccessor): String = Time.format(at)

  private val FullDay = pattern("EEEE, MMMM d")
  private val Weekday = pattern("EEEE, MMM d")
  private val Day     = pattern("EEE, MMM d")
  private val Month   = pattern("MMMM yyyy")
  private val Time    = pattern("h:mm a")

  private def pattern(p: String) = DateTimeFormatter.ofPattern(p, Locale.US)
