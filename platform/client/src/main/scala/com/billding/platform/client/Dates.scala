package com.billding.platform.client

import com.billding.platform.text.Phrase

import scala.scalajs.js

/** Dates and times in words, the way Americans write them, in one place's time (`zone`, such as
  * "America/Denver") or, with none, the phone's own. Instants are milliseconds, as `Dates.ms` reads them.
  */
class Dates(zone: Option[String]):
  private def options(fields: (String, js.Any)*): js.Dictionary[js.Any] =
    js.Dictionary((fields ++ zone.map(z => "timeZone" -> (z: js.Any)))*)

  private def format(at: Double, fields: (String, js.Any)*): String =
    // Some browsers put a narrow no-break space before AM and PM.
    new js.Date(at).asInstanceOf[js.Dynamic].toLocaleString("en-US", options(fields*)).asInstanceOf[String].replace(' ', ' ')

  /** "2026-12-11": which day it is. */
  def key(at: Double): String =
    new js.Date(at).asInstanceOf[js.Dynamic].toLocaleDateString("en-CA", options()).asInstanceOf[String]

  /** Today, as "2026-12-11". */
  def today: String = key(js.Date.now())

  /** How many days on from `now` it is: 0 today, 1 tomorrow. */
  def daysFrom(now: Double, at: Double): Int =
    def utc(key: String) = Dates.ms(key + "T00:00:00Z")
    math.round((utc(key(at)) - utc(key(now))) / Dates.Day).toInt

  /** "Fri, Dec 11" */
  def day(at: Double): String = format(at, "weekday" -> "short", "month" -> "short", "day" -> "numeric")

  /** "December 2026" */
  def month(at: Double): String = format(at, "month" -> "long", "year" -> "numeric")

  /** "5:30 PM", or "5 PM" on the hour. */
  def time(at: Double): String = format(at, "hour" -> "numeric", "minute" -> "2-digit").replace(":00", "")

  /** "Today", "Tomorrow", or "Sun, Dec 13". */
  def relative(now: Double, at: Double): String = daysFrom(now, at) match
    case 0 => "Today"
    case 1 => "Tomorrow"
    case _ => day(at)

  /** "5:30–6:45 PM", or "11 AM–1 PM" across noon. */
  def range(start: Double, end: Double): String =
    val (from, to) = (time(start), time(end))
    if from.takeRight(2) == to.takeRight(2) then s"${from.dropRight(3)}–$to" else s"$from–$to"

/** Dates in the phone's own time. */
object Dates extends Dates(None):
  val Day: Double = 24 * 3600 * 1000.0

  /** An ISO date and time, as milliseconds. */
  def ms(iso: String): Double = new js.Date(iso).getTime()

  /** "Dec 11, 2026, 5:30 PM", however the phone writes it. */
  def full(iso: String): String =
    new js.Date(iso).asInstanceOf[js.Dynamic]
      .toLocaleString(js.undefined, js.Dynamic.literal(dateStyle = "medium", timeStyle = "short")).asInstanceOf[String]

  /** How old someone born on `born` ("2024-03-15") was then: "2 years, 4 months old", or
    * "5 months old" before their first birthday.
    */
  def age(born: String, atIso: String): String =
    val b      = new js.Date(s"${born}T00:00:00")
    val d      = new js.Date(atIso)
    val months = ((d.getFullYear() - b.getFullYear()) * 12 + (d.getMonth() - b.getMonth())).toInt - (if d.getDate() < b.getDate() then 1 else 0)
    val (y, m) = (months / 12, months % 12)
    if months < 0 then "before they were born"
    else if y == 0 then s"${Phrase.count(m, "month")} old"
    else if m == 0 then s"${Phrase.count(y, "year")} old"
    else s"${Phrase.count(y, "year")}, ${Phrase.count(m, "month")} old"
