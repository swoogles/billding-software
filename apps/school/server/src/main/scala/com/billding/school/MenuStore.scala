package com.billding.school

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.db.Pg.given
import zio.*

import java.time.{Instant, LocalDate, YearMonth}
import javax.sql.DataSource

/** Menus and their days, in the `school` schema. */
final class MenuStore(ds: DataSource):
  import MenuStore.*

  private val db = Sql(ds, "school")

  /** Saves a month, replacing any earlier reading of it. */
  def save(menu: ReadMenu, sourceUrl: String, pdf: Array[Byte], by: String): Task[Unit] =
    db.transact("save") {
      val month = menu.month.atDay(1)
      sql"""INSERT INTO menus (month, source_url, pdf, daily_note, read_by, read_at) VALUES ($month, $sourceUrl, $pdf, ${menu.dailyNote}, $by, now())
            ON CONFLICT (month) DO UPDATE SET source_url = EXCLUDED.source_url, pdf = EXCLUDED.pdf,
              daily_note = EXCLUDED.daily_note, read_by = EXCLUDED.read_by, read_at = now()""".update.run()
      sql"DELETE FROM lunch_days WHERE month = $month".update.run()
      batchUpdate(menu.days)(day =>
        sql"""INSERT INTO lunch_days (day, month, no_school, items, vegetarian, allergens, note)
              VALUES (${LocalDate.parse(day.date)}, $month, ${day.noSchool}, ${day.items}, ${day.vegetarian}, ${day.allergens}, ${day.note})""".update
      )
    }.unit

  /** Days from `from` on, and the months that hold them (plus the latest month, for the banner). */
  def lunch(from: LocalDate): Task[(List[LunchDay], List[MenuInfo])] =
    db.connect("lunch") {
      val days = sql"SELECT $DayColumns FROM lunch_days WHERE day >= $from ORDER BY day".query[DayRow].run().toList.map(_.lunchDay)
      val menus =
        sql"""SELECT month, source_url, daily_note, read_at FROM menus
              WHERE month >= date_trunc('month', $from::date) OR month = (SELECT max(month) FROM menus) ORDER BY month"""
          .query[(LocalDate, String, Option[String], Instant)].run().toList
          .map((month, url, note, readAt) => MenuInfo(YearMonth.from(month).toString, url, note, readAt.toString))
      (days, menus)
    }

  def pdf(month: YearMonth): Task[Option[Array[Byte]]] =
    db.connect("pdf")(sql"SELECT pdf FROM menus WHERE month = ${month.atDay(1)}".query[Array[Byte]].run().headOption)

object MenuStore:
  private val DayColumns = SqlLiteral("day, no_school, items, vegetarian, allergens, note")

  /** A `lunch_days` row, in [[DayColumns]] order. */
  private final case class DayRow(
    day: LocalDate, noSchool: Boolean, items: List[String], vegetarian: Boolean, allergens: List[String], note: Option[String],
  ) derives DbCodec:
    def lunchDay: LunchDay = LunchDay(day.toString, noSchool, items, vegetarian, allergens, note)
