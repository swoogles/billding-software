package com.billding.santa

import zio.*

import java.sql.{Connection, ResultSet}
import java.time.{Instant, LocalDate}
import java.util.UUID
import javax.sql.DataSource

/** Exchanges, draws, wishes and gifts, in the `secret_santa` schema.
  *
  * Every read takes the signed-in person's email and returns only what that person may see: the
  * exchanges they're in or run, their own assignment, and their own recipient's wishes. The
  * organizer's view counts progress per person but never joins a giver to a receiver.
  */
final class SantaStore(ds: DataSource):
  import SantaStore.*

  private def withConnection[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause => ZIO.logErrorCause("Secret Santa query failed", cause) @@ ZIOAspect.annotated("stage" -> s"santa-$stage", "app" -> "santa"))

  private def transaction[A](stage: String)(f: Connection => A): Task[A] =
    withConnection(stage) { c =>
      c.setAutoCommit(false)
      try
        val a = f(c)
        c.commit()
        a
      catch
        case e: Throwable =>
          c.rollback()
          throw e
    }

  private def rows[A](rs: ResultSet)(read: ResultSet => A): List[A] =
    val out = List.newBuilder[A]
    while rs.next() do out += read(rs)
    out.result()

  /** Whether `email` is anyone to this app: a member, an organizer, or in a draw. */
  def knows(email: String): Task[Boolean] =
    withConnection("knows") { c =>
      val q = c.prepareStatement(
        """SELECT EXISTS (SELECT 1 FROM members WHERE email = ?) OR EXISTS (SELECT 1 FROM exchanges WHERE organizer = ?)
          |    OR EXISTS (SELECT 1 FROM assignments WHERE giver_email = ? OR receiver_email = ?)""".stripMargin
      )
      (1 to 4).foreach(q.setString(_, email))
      val rs = q.executeQuery()
      rs.next() && rs.getBoolean(1)
    }

  // ---- The signed-in person's own view ---------------------------------------------------------

  def home(email: String, today: LocalDate): Task[List[ExchangeView]] =
    withConnection("home") { c =>
      val ex = c.prepareStatement(
        """SELECT id, name, budget, organizer = ? FROM exchanges e
          |WHERE organizer = ? OR EXISTS (SELECT 1 FROM members m WHERE m.exchange_id = e.id AND m.email = ?)
          |   OR EXISTS (SELECT 1 FROM draws d JOIN assignments a ON a.draw_id = d.id
          |              WHERE d.exchange_id = e.id AND (a.giver_email = ? OR a.receiver_email = ?))
          |ORDER BY created_at""".stripMargin
      )
      (1 to 5).foreach(ex.setString(_, email))
      val exchanges = rows(ex.executeQuery())(r => (r.getObject(1, classOf[UUID]), r.getString(2), r.getString(3), r.getBoolean(4)))
      exchanges.map { (id, name, budget, organizer) =>
        // Their side of each draw: whom they give to (with that person's wishes), and their own list.
        val d = c.prepareStatement(
          """SELECT d.id, d.year, d.budget,
            |       mine.receiver_name, theirs.wishes, theirs.updated_at, mine.bought_at IS NOT NULL,
            |       own.wishes, EXISTS (SELECT 1 FROM assignments r WHERE r.draw_id = d.id AND r.receiver_email = ?)
            |FROM draws d
            |LEFT JOIN assignments mine ON mine.draw_id = d.id AND mine.giver_email = ?
            |LEFT JOIN wishes theirs ON theirs.draw_id = d.id AND theirs.email = mine.receiver_email
            |LEFT JOIN wishes own ON own.draw_id = d.id AND own.email = ?
            |WHERE d.exchange_id = ?
            |  AND EXISTS (SELECT 1 FROM assignments a WHERE a.draw_id = d.id AND (a.giver_email = ? OR a.receiver_email = ?))
            |ORDER BY d.year DESC""".stripMargin
        )
        d.setString(1, email); d.setString(2, email); d.setString(3, email); d.setObject(4, id); d.setString(5, email); d.setString(6, email)
        // Every year the exchange drew, in it or not: when it started, and whether it's still on.
        val s = c.prepareStatement(
          """SELECT d.id, d.year, d.drawn_at,
            |       EXISTS (SELECT 1 FROM assignments a WHERE a.draw_id = d.id AND (a.giver_email = ? OR a.receiver_email = ?))
            |FROM draws d WHERE d.exchange_id = ? ORDER BY d.year DESC""".stripMargin
        )
        s.setString(1, email); s.setString(2, email); s.setObject(3, id)
        val seasons = rows(s.executeQuery())(r => r.getObject(1, classOf[UUID]).toString -> Seasons.of(r.getInt(2), r.getTimestamp(3).toInstant, today).copy(youreIn = r.getBoolean(4)))
        val draws = rows(d.executeQuery()) { r =>
          val recipient = Option(r.getString(4)).map(n => Recipient(n, Option(r.getString(5)).filter(_.trim.nonEmpty), Option(r.getTimestamp(6)).map(_.toInstant.toString)))
          val drawId    = r.getObject(1, classOf[UUID]).toString
          MyDraw(drawId, r.getInt(2), r.getString(3), recipient, r.getBoolean(7), Option(r.getString(8)), r.getBoolean(9), seasons.toMap.get(drawId))
        }
        ExchangeView(id.toString, name, budget, organizer, draws, seasons.map(_._2), board(c, id, today))
      }
    }

  /** Saves their own wishes for a draw they receive in. Nothing happens if the list is the same as
    * before (ignoring surrounding spaces). Otherwise it's saved, and says whom to tell (their
    * Santa) and whether it's the first list or a change: the first time it has something in it,
    * and after that at most once an hour, so a few quick edits make one email. Fails with
    * NotYours if they don't receive in this draw.
    */
  def saveWishes(email: String, drawId: UUID, wishes: String): Task[WishesChange] =
    transaction("wishes") { c =>
      val who = c.prepareStatement(
        """SELECT a.giver_email, a.giver_name, a.receiver_name, a.wishes_told_at, a.wishes_told_at > now() - interval '1 hour',
          |       (SELECT w.wishes FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.receiver_email)
          |FROM assignments a WHERE a.draw_id = ? AND a.receiver_email = ? FOR UPDATE""".stripMargin
      )
      who.setObject(1, drawId); who.setString(2, email)
      val rs = who.executeQuery()
      if !rs.next() then throw NotYours
      val (giver, giverName, receiverName) = (rs.getString(1), rs.getString(2), rs.getString(3))
      val everTold  = rs.getTimestamp(4) != null
      val toldLately = rs.getBoolean(5)
      val before    = Option(rs.getString(6)).getOrElse("")
      if before.trim == wishes.trim then WishesChange.Unchanged
      else
        val up = c.prepareStatement(
          """INSERT INTO wishes (draw_id, email, wishes, updated_at) VALUES (?, ?, ?, now())
            |ON CONFLICT (draw_id, email) DO UPDATE SET wishes = EXCLUDED.wishes, updated_at = now()""".stripMargin
        )
        up.setObject(1, drawId); up.setString(2, email); up.setString(3, wishes); up.executeUpdate()
        if wishes.trim.isEmpty || toldLately then WishesChange.Saved(None)
        else
          val mark = c.prepareStatement("UPDATE assignments SET wishes_told_at = now() WHERE draw_id = ? AND receiver_email = ?")
          mark.setObject(1, drawId); mark.setString(2, email); mark.executeUpdate()
          WishesChange.Saved(Some(Tell(giver, giverName, receiverName, first = !everTold)))
    }

  /** Marks their own gift (as giver) bought or not. Fails with NotYours if they don't give in it. */
  def saveBought(email: String, drawId: UUID, bought: Boolean): Task[Unit] =
    withConnection("bought") { c =>
      val up = c.prepareStatement(
        s"UPDATE assignments SET bought_at = ${if bought then "coalesce(bought_at, now())" else "NULL"} WHERE draw_id = ? AND giver_email = ?"
      )
      up.setObject(1, drawId); up.setString(2, email)
      if up.executeUpdate() == 0 then throw NotYours
    }

  // ---- Organizing ------------------------------------------------------------------------------

  def createExchange(organizer: String, name: String, budget: String): Task[UUID] =
    withConnection("create") { c =>
      val id = UUID.randomUUID()
      val in = c.prepareStatement("INSERT INTO exchanges (id, name, organizer, budget) VALUES (?, ?, ?, ?)")
      in.setObject(1, id); in.setString(2, name); in.setString(3, organizer); in.setString(4, budget)
      in.executeUpdate()
      id
    }

  /** The exchange's name, budget and members, if `email` organizes it. */
  def organized(email: String, exchangeId: UUID): Task[Option[(String, String, List[Member])]] =
    withConnection("organized") { c =>
      val q = c.prepareStatement("SELECT name, budget FROM exchanges WHERE id = ? AND organizer = ?")
      q.setObject(1, exchangeId); q.setString(2, email)
      val rs = q.executeQuery()
      Option.when(rs.next())((rs.getString(1), rs.getString(2))).map { (name, budget) =>
        val m = c.prepareStatement("SELECT name, email, household FROM members WHERE exchange_id = ? ORDER BY household, name")
        m.setObject(1, exchangeId)
        (name, budget, rows(m.executeQuery())(r => Member(r.getString(1), r.getString(2), r.getString(3))))
      }
    }

  /** Each draw's progress, person by person, with no pairings. Only for the organizer. */
  /** The latest draw's progress, for anyone in the exchange: names and marks only. */
  private def board(c: Connection, exchangeId: UUID, today: LocalDate): Option[DrawStatus] =
    statusesIn(c, exchangeId, today).headOption.map(d => d.copy(id = "", letter = "", people = d.people.map(_.copy(email = "", wishes = None))))

  def statuses(exchangeId: UUID, today: LocalDate): Task[List[DrawStatus]] =
    withConnection("statuses")(statusesIn(_, exchangeId, today))

  private def statusesIn(c: Connection, exchangeId: UUID, today: LocalDate): List[DrawStatus] =
    locally {
      val d = c.prepareStatement("SELECT id, year, letter, drawn_at FROM draws WHERE exchange_id = ? ORDER BY year DESC")
      d.setObject(1, exchangeId)
      rows(d.executeQuery())(r => (r.getObject(1, classOf[UUID]), r.getInt(2), r.getString(3), r.getTimestamp(4).toInstant)).map { (id, year, letter, drawnAt) =>
        // Each person once: as giver (emailed, bought) and, separately, as receiver (wishes).
        val p = c.prepareStatement(
          """SELECT a.giver_name, a.giver_email, a.emailed_at IS NOT NULL,
            |       EXISTS (SELECT 1 FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.giver_email AND btrim(w.wishes) <> ''),
            |       a.bought_at IS NOT NULL,
            |       (SELECT w.wishes FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.giver_email)
            |FROM assignments a WHERE a.draw_id = ? ORDER BY a.giver_name""".stripMargin
        )
        p.setObject(1, id)
        DrawStatus(id.toString, year, letter, rows(p.executeQuery())(r => PersonStatus(r.getString(1), r.getString(2), r.getBoolean(3), r.getBoolean(4), r.getBoolean(5), Option(r.getString(6)))),
          Some(Seasons.of(year, drawnAt, today)))
      }
    }

  def updateExchange(exchangeId: UUID, name: String, budget: String): Task[Unit] =
    withConnection("update") { c =>
      val up = c.prepareStatement("UPDATE exchanges SET name = ?, budget = ? WHERE id = ?")
      up.setString(1, name); up.setString(2, budget); up.setObject(3, exchangeId); up.executeUpdate()
    }

  def replaceMembers(exchangeId: UUID, members: List[Member]): Task[Unit] =
    transaction("members") { c =>
      val del = c.prepareStatement("DELETE FROM members WHERE exchange_id = ?")
      del.setObject(1, exchangeId); del.executeUpdate()
      val in = c.prepareStatement("INSERT INTO members (exchange_id, email, name, household) VALUES (?, ?, ?, ?)")
      members.foreach { m =>
        in.setObject(1, exchangeId); in.setString(2, m.email); in.setString(3, m.name); in.setString(4, m.household); in.addBatch()
      }
      in.executeBatch()
    }

  /** Saves a year's draw. Fails with AlreadyDrawn if the exchange already has one that year. */
  def saveDraw(exchangeId: UUID, year: Int, letter: String, budget: String, by: String, pairs: List[Draw.Pair]): Task[UUID] =
    transaction("draw") { c =>
      val exists = c.prepareStatement("SELECT 1 FROM draws WHERE exchange_id = ? AND year = ?")
      exists.setObject(1, exchangeId); exists.setInt(2, year)
      if exists.executeQuery().next() then throw AlreadyDrawn
      val id = UUID.randomUUID()
      val d  = c.prepareStatement("INSERT INTO draws (id, exchange_id, year, letter, budget, drawn_by) VALUES (?, ?, ?, ?, ?, ?)")
      d.setObject(1, id); d.setObject(2, exchangeId); d.setInt(3, year); d.setString(4, letter); d.setString(5, budget); d.setString(6, by)
      d.executeUpdate()
      val a = c.prepareStatement("INSERT INTO assignments (draw_id, giver_email, giver_name, receiver_email, receiver_name) VALUES (?, ?, ?, ?, ?)")
      pairs.foreach { p =>
        a.setObject(1, id); a.setString(2, p.giver.email); a.setString(3, p.giver.name); a.setString(4, p.receiver.email); a.setString(5, p.receiver.name)
        a.addBatch()
      }
      a.executeBatch()
      id
    }

  /** The year a draw is for, if it exists: what decides whether its season has ended. */
  def drawYear(drawId: UUID): Task[Option[Int]] =
    withConnection("draw-year") { c =>
      val q = c.prepareStatement("SELECT year FROM draws WHERE id = ?")
      q.setObject(1, drawId)
      val rs = q.executeQuery()
      Option.when(rs.next())(rs.getInt(1))
    }

  /** Everyone in any of the exchange's draws, by email, with their name and the latest year: who
    * mustn't silently drop out of the members list.
    */
  def drawnPeople(exchangeId: UUID): Task[Map[String, (String, Int)]] =
    withConnection("drawn-people") { c =>
      val q = c.prepareStatement(
        """SELECT a.giver_email, a.giver_name, max(d.year) FROM assignments a JOIN draws d ON d.id = a.draw_id
          |WHERE d.exchange_id = ? GROUP BY a.giver_email, a.giver_name""".stripMargin
      )
      q.setObject(1, exchangeId)
      rows(q.executeQuery())(r => r.getString(1) -> (r.getString(2), r.getInt(3))).toMap
    }

  /** Moves a person from one email to another everywhere in the exchange: the members list, every
    * draw (as giver and receiver), their wishes, reminders and never-pairs. False if `from` isn't
    * in the exchange; fails with EmailTaken if `to` already is.
    */
  def changeEmail(exchangeId: UUID, from: String, to: String): Task[Boolean] =
    transaction("change-email") { c =>
      val taken = c.prepareStatement("SELECT 1 FROM members WHERE exchange_id = ? AND email = ?")
      taken.setObject(1, exchangeId); taken.setString(2, to)
      if taken.executeQuery().next() then throw EmailTaken
      val draws = "(SELECT id FROM draws WHERE exchange_id = ?)"
      def run(sql: String): Int =
        val st = c.prepareStatement(sql)
        st.setString(1, to); st.setString(2, from); st.setObject(3, exchangeId)
        st.executeUpdate()
      val moved = run("UPDATE members SET email = ? WHERE email = ? AND exchange_id = ?")
      val gave  = run(s"UPDATE assignments SET giver_email = ? WHERE giver_email = ? AND draw_id IN $draws")
      run(s"UPDATE assignments SET receiver_email = ? WHERE receiver_email = ? AND draw_id IN $draws")
      run(s"UPDATE wishes SET email = ? WHERE email = ? AND draw_id IN $draws")
      run(s"UPDATE nudges SET email = ? WHERE email = ? AND draw_id IN $draws")
      run("UPDATE never_pairs SET giver_email = ? WHERE giver_email = ? AND exchange_id = ?")
      run("UPDATE never_pairs SET receiver_email = ? WHERE receiver_email = ? AND exchange_id = ?")
      moved + gave > 0
    }

  /** The organizer of the exchange a draw belongs to. */
  def drawOrganizer(drawId: UUID): Task[Option[String]] =
    withConnection("draw-organizer") { c =>
      val q = c.prepareStatement("SELECT e.organizer FROM draws d JOIN exchanges e ON e.id = d.exchange_id WHERE d.id = ?")
      q.setObject(1, drawId)
      val rs = q.executeQuery()
      Option.when(rs.next())(rs.getString(1))
    }

  // ---- Who mustn't draw whom ---------------------------------------------------------------

  def neverPairs(exchangeId: UUID): Task[List[NeverPair]] =
    withConnection("never-pairs") { c =>
      val q = c.prepareStatement("SELECT giver_email, receiver_email FROM never_pairs WHERE exchange_id = ? ORDER BY giver_email, receiver_email")
      q.setObject(1, exchangeId)
      rows(q.executeQuery())(r => NeverPair(r.getString(1), r.getString(2)))
    }

  def replaceNeverPairs(exchangeId: UUID, pairs: List[NeverPair]): Task[Unit] =
    transaction("never-pairs-save") { c =>
      val del = c.prepareStatement("DELETE FROM never_pairs WHERE exchange_id = ?")
      del.setObject(1, exchangeId); del.executeUpdate()
      val in = c.prepareStatement("INSERT INTO never_pairs (exchange_id, giver_email, receiver_email) VALUES (?, ?, ?) ON CONFLICT DO NOTHING")
      pairs.foreach { p => in.setObject(1, exchangeId); in.setString(2, p.giver); in.setString(3, p.receiver); in.addBatch() }
      in.executeBatch()
    }

  /** The latest draw before `year`, and its pairs (giver, receiver emails): what this year avoids.
    * For the draw only; never sent to anyone.
    */
  def previousPairs(exchangeId: UUID, year: Int): Task[Option[(Int, Set[(String, String)])]] =
    withConnection("previous-pairs") { c =>
      val d = c.prepareStatement("SELECT id, year FROM draws WHERE exchange_id = ? AND year < ? ORDER BY year DESC LIMIT 1")
      d.setObject(1, exchangeId); d.setInt(2, year)
      val rs = d.executeQuery()
      Option.when(rs.next())((rs.getObject(1, classOf[UUID]), rs.getInt(2))).map { (id, y) =>
        val a = c.prepareStatement("SELECT giver_email, receiver_email FROM assignments WHERE draw_id = ?")
        a.setObject(1, id)
        (y, rows(a.executeQuery())(r => (r.getString(1), r.getString(2))).toSet)
      }
    }

  // ---- Sending ---------------------------------------------------------------------------------

  /** The next assignment letter still to send, oldest draw first, skipping ones that keep failing. */
  def nextUnsent: Task[Option[Unsent]] =
    withConnection("next-unsent") { c =>
      val q = c.prepareStatement(
        """SELECT a.draw_id, a.giver_email, a.giver_name, a.receiver_name, d.letter, d.budget, e.name
          |FROM assignments a JOIN draws d ON d.id = a.draw_id JOIN exchanges e ON e.id = d.exchange_id
          |WHERE a.emailed_at IS NULL AND a.send_failures < ?
          |ORDER BY d.drawn_at, a.giver_name LIMIT 1""".stripMargin
      )
      q.setInt(1, MaxSendFailures)
      val rs = q.executeQuery()
      Option.when(rs.next())(Unsent(rs.getObject(1, classOf[UUID]), rs.getString(2), rs.getString(3), rs.getString(4), rs.getString(5), rs.getString(6), rs.getString(7)))
    }

  def markSent(drawId: UUID, giver: String): Task[Unit] =
    withConnection("mark-sent") { c =>
      val up = c.prepareStatement("UPDATE assignments SET emailed_at = now() WHERE draw_id = ? AND giver_email = ?")
      up.setObject(1, drawId); up.setString(2, giver); up.executeUpdate()
    }

  def markFailed(drawId: UUID, giver: String): Task[Unit] =
    withConnection("mark-failed") { c =>
      val up = c.prepareStatement("UPDATE assignments SET send_failures = send_failures + 1 WHERE draw_id = ? AND giver_email = ?")
      up.setObject(1, drawId); up.setString(2, giver); up.executeUpdate()
    }

  /** Who is behind in a draw, and wasn't reminded of the same thing in the last 20 hours:
    * no wish list yet ("wishes"), or a recipient with a list and nothing bought yet ("buy").
    * Records each reminder as it's returned, so a second tap sends nothing new.
    */
  def dueReminders(drawId: UUID): Task[(List[Reminder], Int)] =
    transaction("reminders") { c =>
      def candidates(kind: String, sql: String) =
        val q = c.prepareStatement(sql)
        q.setObject(1, drawId)
        rows(q.executeQuery())(r => Reminder(kind, r.getString(1), r.getString(2), Option(r.getString(3))))
      val noWishes = candidates("wishes",
        """SELECT a.receiver_email, a.receiver_name, NULL FROM assignments a
          |WHERE a.draw_id = ? AND NOT EXISTS (SELECT 1 FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.receiver_email AND btrim(w.wishes) <> '')""".stripMargin)
      val notBought = candidates("buy",
        """SELECT a.giver_email, a.giver_name, a.receiver_name FROM assignments a
          |WHERE a.draw_id = ? AND a.bought_at IS NULL
          |  AND EXISTS (SELECT 1 FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.receiver_email AND btrim(w.wishes) <> '')""".stripMargin)
      val recent = c.prepareStatement("SELECT 1 FROM nudges WHERE draw_id = ? AND email = ? AND kind = ? AND sent_at > now() - interval '20 hours'")
      val record = c.prepareStatement("INSERT INTO nudges (draw_id, email, kind) VALUES (?, ?, ?)")
      val (due, skipped) = (noWishes ++ notBought).partition { r =>
        recent.setObject(1, drawId); recent.setString(2, r.email); recent.setString(3, r.kind)
        !recent.executeQuery().next()
      }
      due.foreach { r =>
        record.setObject(1, drawId); record.setString(2, r.email); record.setString(3, r.kind); record.addBatch()
      }
      record.executeBatch()
      (due, skipped.size)
    }

object SantaStore:
  /** Asked about a draw they aren't in (as giver or receiver, whichever the action needs). */
  case object NotYours extends Exception("not your draw")

  case object AlreadyDrawn extends Exception("already drawn this year")

  case object EmailTaken extends Exception("that email is already in the exchange")

  /** A letter is retried this many times, then left for the organizer to see as not emailed. */
  val MaxSendFailures = 5

  final case class Unsent(drawId: UUID, giverEmail: String, giverName: String, receiverName: String, letter: String, budget: String, exchange: String)

  final case class Reminder(kind: String, email: String, name: String, recipient: Option[String])

  /** Whom to email about a wish list, and whether it's the first one or a change. */
  final case class Tell(giver: String, giverName: String, receiverName: String, first: Boolean)

  enum WishesChange:
    case Unchanged
    case Saved(tell: Option[Tell])
