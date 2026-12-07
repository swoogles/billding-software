package com.billding.school

/** The lunch list as rows: week headings, school days, and runs of no-school days folded into
  * one line. Dates are ISO strings, so this runs the same on the server and the phone (plain
  * calendar math, no java.time in the browser).
  */
object Schedule:
  sealed trait Row
  final case class Week(label: String)                                        extends Row
  final case class SchoolDay(day: LunchDay, label: String, tag: Option[String]) extends Row
  final case class NoSchool(text: String, note: Option[String])               extends Row

  private val Months   = Vector("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
  private val Weekdays = Vector("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")

  /** Days since 1970-01-01 (Howard Hinnant's days_from_civil). */
  def epochDay(iso: String): Long =
    val Array(y0, m, d) = iso.take(10).split("-").map(_.toInt)
    val y   = if m <= 2 then y0 - 1 else y0
    val era = (if y >= 0 then y else y - 399) / 400
    val yoe = y - era * 400
    val doy = (153 * (m + (if m > 2 then -3 else 9)) + 2) / 5 + d - 1
    val doe = yoe * 365 + yoe / 4 - yoe / 100 + doy
    era.toLong * 146097 + doe - 719468

  /** 0 is Monday. */
  def weekday(iso: String): Int = Math.floorMod(epochDay(iso) + 3, 7).toInt

  private def monthDay(iso: String) = s"${Months(iso.slice(5, 7).toInt - 1)} ${iso.slice(8, 10).toInt}"

  /** "Tue 8". */
  def short(iso: String): String = s"${Weekdays(weekday(iso))} ${iso.slice(8, 10).toInt}"

  private def monday(iso: String) = epochDay(iso) - weekday(iso)

  def rows(days: List[LunchDay], today: String): List[Row] =
    val upcoming  = days.filter(_.date >= today).sortBy(_.date)
    val todayN    = epochDay(today)
    val thisWeek  = monday(today)
    def weekLabel(d: String) =
      monday(d) - thisWeek match
        case 0 => "This week"
        case 7 => "Next week"
        case _ => s"Week of ${monthDay(Schedule.fromEpochDay(monday(d)))}"
    val out       = List.newBuilder[Row]
    var lastWeek  = Long.MinValue
    var rest      = upcoming
    while rest.nonEmpty do
      val day = rest.head
      if day.noSchool then
        // A run is no-school days with nothing but weekends between them.
        var run = List(day)
        var more = rest.tail
        while more.nonEmpty && more.head.noSchool && epochDay(more.head.date) - epochDay(run.last.date) <= 3 do
          run = run :+ more.head
          more = more.tail
        val text =
          if run.size == 1 then s"${Weekdays(weekday(day.date))}, ${monthDay(day.date)}: no school"
          else s"${monthDay(day.date)} – ${monthDay(run.last.date)}: no school"
        out += NoSchool(text, run.flatMap(_.note).headOption)
        rest = more
      else
        if monday(day.date) != lastWeek then
          out += Week(weekLabel(day.date))
          lastWeek = monday(day.date)
        val tag = epochDay(day.date) - todayN match
          case 0 => Some("Today")
          case 1 => Some("Tomorrow")
          case _ => None
        out += SchoolDay(day, short(day.date), tag)
        rest = rest.tail
    out.result()

  /** The ISO date for days since 1970-01-01 (Hinnant's civil_from_days). */
  def fromEpochDay(n: Long): String =
    val z   = n + 719468
    val era = (if z >= 0 then z else z - 146096) / 146097
    val doe = z - era * 146097
    val yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
    val doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
    val mp  = (5 * doy + 2) / 153
    val d   = doy - (153 * mp + 2) / 5 + 1
    val m   = if mp < 10 then mp + 3 else mp - 9
    val y   = yoe + era * 400 + (if m <= 2 then 1 else 0)
    f"$y%04d-$m%02d-$d%02d"

  /** The month after "2026-12": "2027-01". */
  def nextMonth(month: String): String =
    val y = month.take(4).toInt
    val m = month.slice(5, 7).toInt
    if m == 12 then f"${y + 1}%04d-01" else f"$y%04d-${m + 1}%02d"

  def monthName(month: String): String =
    Vector("January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December")(month.slice(5, 7).toInt - 1)
