package com.billding.school

import zio.*

import java.sql.{Connection, Date}
import java.time.{LocalDate, YearMonth}
import javax.sql.DataSource

/** Menus and their days, in the `school` schema. */
final class MenuStore(ds: DataSource):
  private def withConnection[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause => ZIO.logErrorCause("School query failed", cause) @@ ZIOAspect.annotated("stage", s"school-$stage"))

  /** Saves a month, replacing any earlier reading of it. */
  def save(menu: ReadMenu, sourceUrl: String, pdf: Array[Byte], by: String): Task[Unit] =
    withConnection("save") { c =>
      c.setAutoCommit(false)
      try
        val month = Date.valueOf(menu.month.atDay(1))
        val m = c.prepareStatement(
          """INSERT INTO menus (month, source_url, pdf, daily_note, read_by, read_at) VALUES (?, ?, ?, ?, ?, now())
            |ON CONFLICT (month) DO UPDATE SET source_url = EXCLUDED.source_url, pdf = EXCLUDED.pdf,
            |  daily_note = EXCLUDED.daily_note, read_by = EXCLUDED.read_by, read_at = now()""".stripMargin
        )
        m.setDate(1, month); m.setString(2, sourceUrl); m.setBytes(3, pdf); m.setString(4, menu.dailyNote.orNull); m.setString(5, by)
        m.executeUpdate()
        val d = c.prepareStatement("DELETE FROM lunch_days WHERE month = ?")
        d.setDate(1, month); d.executeUpdate()
        val ins = c.prepareStatement(
          "INSERT INTO lunch_days (day, month, no_school, items, vegetarian, allergens, note) VALUES (?, ?, ?, ?, ?, ?, ?)"
        )
        menu.days.foreach { day =>
          ins.setDate(1, Date.valueOf(LocalDate.parse(day.date))); ins.setDate(2, month); ins.setBoolean(3, day.noSchool)
          ins.setArray(4, c.createArrayOf("text", day.items.toArray[AnyRef])); ins.setBoolean(5, day.vegetarian)
          ins.setArray(6, c.createArrayOf("text", day.allergens.toArray[AnyRef])); ins.setString(7, day.note.orNull)
          ins.addBatch()
        }
        ins.executeBatch()
        c.commit()
      catch
        case e: Throwable =>
          c.rollback()
          throw e
    }

  /** Days from `from` on, and the months that hold them (plus the latest month, for the banner). */
  def lunch(from: LocalDate): Task[(List[LunchDay], List[MenuInfo])] =
    withConnection("lunch") { c =>
      val q = c.prepareStatement(
        "SELECT day, no_school, items, vegetarian, allergens, note FROM lunch_days WHERE day >= ? ORDER BY day"
      )
      q.setDate(1, Date.valueOf(from))
      val rs   = q.executeQuery()
      val days = List.newBuilder[LunchDay]
      def texts(i: Int) = Option(rs.getArray(i)).fold(List.empty[String])(_.getArray.asInstanceOf[Array[String]].toList)
      while rs.next() do
        days += LunchDay(rs.getDate(1).toLocalDate.toString, rs.getBoolean(2), texts(3), rs.getBoolean(4), texts(5), Option(rs.getString(6)))
      val m = c.prepareStatement(
        """SELECT month, source_url, daily_note, read_at FROM menus
          |WHERE month >= date_trunc('month', ?::date) OR month = (SELECT max(month) FROM menus) ORDER BY month""".stripMargin
      )
      m.setDate(1, Date.valueOf(from))
      val ms    = m.executeQuery()
      val menus = List.newBuilder[MenuInfo]
      while ms.next() do
        menus += MenuInfo(YearMonth.from(ms.getDate(1).toLocalDate).toString, ms.getString(2), Option(ms.getString(3)), ms.getTimestamp(4).toInstant.toString)
      (days.result(), menus.result())
    }

  def pdf(month: YearMonth): Task[Option[Array[Byte]]] =
    withConnection("pdf") { c =>
      val q = c.prepareStatement("SELECT pdf FROM menus WHERE month = ?")
      q.setDate(1, Date.valueOf(month.atDay(1)))
      val rs = q.executeQuery()
      Option.when(rs.next())(rs.getBytes(1))
    }
