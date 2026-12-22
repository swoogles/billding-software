package com.billding.santa

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.db.Pg.given
import zio.*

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

  private val db = Sql(ds, "santa")

  /** Whether `email` is anyone to this app: a member, an organizer, or in a draw. */
  def knows(email: String): Task[Boolean] =
    db.connect("knows") {
      sql"""SELECT EXISTS (SELECT 1 FROM members WHERE email = $email) OR EXISTS (SELECT 1 FROM exchanges WHERE organizer = $email)
              OR EXISTS (SELECT 1 FROM assignments WHERE giver_email = $email OR receiver_email = $email)""".query[Boolean].run().head
    }

  // ---- The signed-in person's own view ---------------------------------------------------------

  def home(email: String, today: LocalDate): Task[List[ExchangeView]] =
    db.connect("home") {
      val exchanges =
        sql"""SELECT id, name, budget, organizer = $email FROM exchanges e
              WHERE organizer = $email OR EXISTS (SELECT 1 FROM members m WHERE m.exchange_id = e.id AND m.email = $email)
                 OR EXISTS (SELECT 1 FROM draws d JOIN assignments a ON a.draw_id = d.id
                            WHERE d.exchange_id = e.id AND (a.giver_email = $email OR a.receiver_email = $email))
              ORDER BY created_at""".query[(UUID, String, String, Boolean)].run().toList
      exchanges.map { (id, name, budget, organizer) =>
        // Every year the exchange drew, in it or not: when it started, and whether it's still on.
        val seasons =
          sql"""SELECT d.id, d.year, d.drawn_at,
                       EXISTS (SELECT 1 FROM assignments a WHERE a.draw_id = d.id AND (a.giver_email = $email OR a.receiver_email = $email))
                FROM draws d WHERE d.exchange_id = $id ORDER BY d.year DESC""".query[(UUID, Int, Instant, Boolean)].run().toList
            .map((drawId, year, drawnAt, in) => drawId.toString -> Seasons.of(year, drawnAt, today).copy(youreIn = in))
        // Their side of each draw: whom they give to (with that person's wishes), and their own list.
        val draws =
          sql"""SELECT d.id, d.year, d.budget,
                       mine.receiver_name, theirs.wishes, theirs.updated_at, mine.bought_at IS NOT NULL,
                       own.wishes, EXISTS (SELECT 1 FROM assignments r WHERE r.draw_id = d.id AND r.receiver_email = $email)
                FROM draws d
                LEFT JOIN assignments mine ON mine.draw_id = d.id AND mine.giver_email = $email
                LEFT JOIN wishes theirs ON theirs.draw_id = d.id AND theirs.email = mine.receiver_email
                LEFT JOIN wishes own ON own.draw_id = d.id AND own.email = $email
                WHERE d.exchange_id = $id
                  AND EXISTS (SELECT 1 FROM assignments a WHERE a.draw_id = d.id AND (a.giver_email = $email OR a.receiver_email = $email))
                ORDER BY d.year DESC""".query[MyDrawRow].run().toList.map(_.myDraw(seasons.toMap))
        ExchangeView(id.toString, name, budget, organizer, draws, seasons.map(_._2), board(id, today))
      }
    }

  /** Saves their own wishes for a draw they receive in. Nothing happens if the list is the same as
    * before (ignoring surrounding spaces). Otherwise it's saved, and says whom to tell (their
    * Santa) and whether it's the first list or a change: the first time it has something in it,
    * and after that at most once an hour, so a few quick edits make one email. Fails with
    * NotYours if they don't receive in this draw.
    */
  def saveWishes(email: String, drawId: UUID, wishes: String): Task[WishesChange] =
    db.transact("wishes") {
      val who =
        sql"""SELECT a.giver_email, a.giver_name, a.receiver_name, a.wishes_told_at IS NOT NULL,
                     coalesce(a.wishes_told_at > now() - interval '1 hour', false),
                     (SELECT w.wishes FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.receiver_email)
              FROM assignments a WHERE a.draw_id = $drawId AND a.receiver_email = $email FOR UPDATE"""
          .query[(String, String, String, Boolean, Boolean, Option[String])].run().headOption.getOrElse(throw NotYours)
      val (giver, giverName, receiverName, everTold, toldLately, before) = who
      if before.getOrElse("").trim == wishes.trim then WishesChange.Unchanged
      else
        sql"""INSERT INTO wishes (draw_id, email, wishes, updated_at) VALUES ($drawId, $email, $wishes, now())
              ON CONFLICT (draw_id, email) DO UPDATE SET wishes = EXCLUDED.wishes, updated_at = now()""".update.run()
        if wishes.trim.isEmpty || toldLately then WishesChange.Saved(None)
        else
          sql"UPDATE assignments SET wishes_told_at = now() WHERE draw_id = $drawId AND receiver_email = $email".update.run()
          WishesChange.Saved(Some(Tell(giver, giverName, receiverName, first = !everTold)))
    }

  /** Marks their own gift (as giver) bought or not. Fails with NotYours if they don't give in it. */
  def saveBought(email: String, drawId: UUID, bought: Boolean): Task[Unit] =
    db.connect("bought") {
      val to = if bought then BoughtNow else BoughtNot
      if sql"UPDATE assignments SET bought_at = $to WHERE draw_id = $drawId AND giver_email = $email".update.run() == 0 then throw NotYours
    }

  // ---- Organizing ------------------------------------------------------------------------------

  def createExchange(organizer: String, name: String, budget: String): Task[UUID] =
    db.connect("create") {
      val id = UUID.randomUUID()
      sql"INSERT INTO exchanges (id, name, organizer, budget) VALUES ($id, $name, $organizer, $budget)".update.run()
      id
    }

  /** The exchange's name, budget and members, if `email` organizes it. */
  def organized(email: String, exchangeId: UUID): Task[Option[(String, String, List[Member])]] =
    db.connect("organized") {
      sql"SELECT name, budget FROM exchanges WHERE id = $exchangeId AND organizer = $email".query[(String, String)].run().headOption.map { (name, budget) =>
        val members = sql"SELECT name, email, household FROM members WHERE exchange_id = $exchangeId ORDER BY household, name"
          .query[(String, String, String)].run().toList.map(Member(_, _, _))
        (name, budget, members)
      }
    }

  /** The latest draw's progress, for anyone in the exchange: names and marks only. */
  private def board(exchangeId: UUID, today: LocalDate)(using DbCon): Option[DrawStatus] =
    statusesIn(exchangeId, today).headOption.map(d => d.copy(id = "", letter = "", people = d.people.map(_.copy(email = "", wishes = None))))

  /** Each draw's progress, person by person, with no pairings. Only for the organizer. */
  def statuses(exchangeId: UUID, today: LocalDate): Task[List[DrawStatus]] =
    db.connect("statuses")(statusesIn(exchangeId, today))

  private def statusesIn(exchangeId: UUID, today: LocalDate)(using DbCon): List[DrawStatus] =
    sql"SELECT id, year, letter, drawn_at FROM draws WHERE exchange_id = $exchangeId ORDER BY year DESC"
      .query[(UUID, Int, String, Instant)].run().toList.map { (id, year, letter, drawnAt) =>
        // Each person once: as giver (emailed, bought) and, separately, as receiver (wishes).
        val people =
          sql"""SELECT a.giver_name, a.giver_email, a.emailed_at IS NOT NULL,
                       EXISTS (SELECT 1 FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.giver_email AND btrim(w.wishes) <> ''),
                       a.bought_at IS NOT NULL,
                       (SELECT w.wishes FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.giver_email)
                FROM assignments a WHERE a.draw_id = $id ORDER BY a.giver_name""".query[PersonRow].run().toList.map(_.status)
        DrawStatus(id.toString, year, letter, people, Some(Seasons.of(year, drawnAt, today)))
      }

  def updateExchange(exchangeId: UUID, name: String, budget: String): Task[Unit] =
    db.connect("update")(sql"UPDATE exchanges SET name = $name, budget = $budget WHERE id = $exchangeId".update.run()).unit

  def replaceMembers(exchangeId: UUID, members: List[Member]): Task[Unit] =
    db.transact("members") {
      sql"DELETE FROM members WHERE exchange_id = $exchangeId".update.run()
      batchUpdate(members)(m =>
        sql"INSERT INTO members (exchange_id, email, name, household) VALUES ($exchangeId, ${m.email}, ${m.name}, ${m.household})".update
      )
    }.unit

  /** Saves a year's draw. Fails with AlreadyDrawn if the exchange already has one that year. */
  def saveDraw(exchangeId: UUID, year: Int, letter: String, budget: String, by: String, pairs: List[Draw.Pair]): Task[UUID] =
    db.transact("draw") {
      if sql"SELECT 1 FROM draws WHERE exchange_id = $exchangeId AND year = $year".query[Int].run().nonEmpty then throw AlreadyDrawn
      val id = UUID.randomUUID()
      sql"""INSERT INTO draws (id, exchange_id, year, letter, budget, drawn_by)
            VALUES ($id, $exchangeId, $year, $letter, $budget, $by)""".update.run()
      batchUpdate(pairs)(p =>
        sql"""INSERT INTO assignments (draw_id, giver_email, giver_name, receiver_email, receiver_name)
              VALUES ($id, ${p.giver.email}, ${p.giver.name}, ${p.receiver.email}, ${p.receiver.name})""".update
      )
      id
    }

  /** The year a draw is for, if it exists: what decides whether its season has ended. */
  def drawYear(drawId: UUID): Task[Option[Int]] =
    db.connect("draw-year")(sql"SELECT year FROM draws WHERE id = $drawId".query[Int].run().headOption)

  /** Everyone in any of the exchange's draws, by email, with their name and the latest year: who
    * mustn't silently drop out of the members list.
    */
  def drawnPeople(exchangeId: UUID): Task[Map[String, (String, Int)]] =
    db.connect("drawn-people") {
      sql"""SELECT a.giver_email, a.giver_name, max(d.year) FROM assignments a JOIN draws d ON d.id = a.draw_id
            WHERE d.exchange_id = $exchangeId GROUP BY a.giver_email, a.giver_name""".query[(String, String, Int)].run()
        .map((email, name, year) => email -> (name, year)).toMap
    }

  /** Moves a person from one email to another everywhere in the exchange: the members list, every
    * draw (as giver and receiver), their wishes, reminders and never-pairs. False if `from` isn't
    * in the exchange; fails with EmailTaken if `to` already is.
    */
  def changeEmail(exchangeId: UUID, from: String, to: String): Task[Boolean] =
    db.transact("change-email") {
      if sql"SELECT 1 FROM members WHERE exchange_id = $exchangeId AND email = $to".query[Int].run().nonEmpty then throw EmailTaken
      val moved = sql"UPDATE members SET email = $to WHERE email = $from AND exchange_id = $exchangeId".update.run()
      val gave  = sql"UPDATE assignments SET giver_email = $to WHERE giver_email = $from AND draw_id IN (SELECT id FROM draws WHERE exchange_id = $exchangeId)".update.run()
      sql"UPDATE assignments SET receiver_email = $to WHERE receiver_email = $from AND draw_id IN (SELECT id FROM draws WHERE exchange_id = $exchangeId)".update.run()
      sql"UPDATE wishes SET email = $to WHERE email = $from AND draw_id IN (SELECT id FROM draws WHERE exchange_id = $exchangeId)".update.run()
      sql"UPDATE nudges SET email = $to WHERE email = $from AND draw_id IN (SELECT id FROM draws WHERE exchange_id = $exchangeId)".update.run()
      sql"UPDATE never_pairs SET giver_email = $to WHERE giver_email = $from AND exchange_id = $exchangeId".update.run()
      sql"UPDATE never_pairs SET receiver_email = $to WHERE receiver_email = $from AND exchange_id = $exchangeId".update.run()
      moved + gave > 0
    }

  /** The organizer of the exchange a draw belongs to. */
  def drawOrganizer(drawId: UUID): Task[Option[String]] =
    db.connect("draw-organizer") {
      sql"SELECT e.organizer FROM draws d JOIN exchanges e ON e.id = d.exchange_id WHERE d.id = $drawId".query[String].run().headOption
    }

  // ---- Who mustn't draw whom ---------------------------------------------------------------

  def neverPairs(exchangeId: UUID): Task[List[NeverPair]] =
    db.connect("never-pairs") {
      sql"SELECT giver_email, receiver_email FROM never_pairs WHERE exchange_id = $exchangeId ORDER BY giver_email, receiver_email"
        .query[(String, String)].run().toList.map(NeverPair(_, _))
    }

  def replaceNeverPairs(exchangeId: UUID, pairs: List[NeverPair]): Task[Unit] =
    db.transact("never-pairs-save") {
      sql"DELETE FROM never_pairs WHERE exchange_id = $exchangeId".update.run()
      batchUpdate(pairs)(p =>
        sql"INSERT INTO never_pairs (exchange_id, giver_email, receiver_email) VALUES ($exchangeId, ${p.giver}, ${p.receiver}) ON CONFLICT DO NOTHING".update
      )
    }.unit

  /** The latest draw before `year`, and its pairs (giver, receiver emails): what this year avoids.
    * For the draw only; never sent to anyone.
    */
  def previousPairs(exchangeId: UUID, year: Int): Task[Option[(Int, Set[(String, String)])]] =
    db.connect("previous-pairs") {
      sql"SELECT id, year FROM draws WHERE exchange_id = $exchangeId AND year < $year ORDER BY year DESC LIMIT 1"
        .query[(UUID, Int)].run().headOption.map { (id, y) =>
          (y, sql"SELECT giver_email, receiver_email FROM assignments WHERE draw_id = $id".query[(String, String)].run().toSet)
        }
    }

  // ---- Sending ---------------------------------------------------------------------------------

  /** The next assignment letter still to send, oldest draw first, skipping ones that keep failing. */
  def nextUnsent: Task[Option[Unsent]] =
    db.connect("next-unsent") {
      sql"""SELECT a.draw_id, a.giver_email, a.giver_name, a.receiver_name, d.letter, d.budget, e.name
            FROM assignments a JOIN draws d ON d.id = a.draw_id JOIN exchanges e ON e.id = d.exchange_id
            WHERE a.emailed_at IS NULL AND a.send_failures < $MaxSendFailures
            ORDER BY d.drawn_at, a.giver_name LIMIT 1""".query[Unsent].run().headOption
    }

  def markSent(drawId: UUID, giver: String): Task[Unit] =
    db.connect("mark-sent")(sql"UPDATE assignments SET emailed_at = now() WHERE draw_id = $drawId AND giver_email = $giver".update.run()).unit

  def markFailed(drawId: UUID, giver: String): Task[Unit] =
    db.connect("mark-failed") {
      sql"UPDATE assignments SET send_failures = send_failures + 1 WHERE draw_id = $drawId AND giver_email = $giver".update.run()
    }.unit

  /** Who is behind in a draw, and wasn't reminded of the same thing in the last 20 hours:
    * no wish list yet ("wishes"), or a recipient with a list and nothing bought yet ("buy").
    * Records each reminder as it's returned, so a second tap sends nothing new.
    */
  def dueReminders(drawId: UUID): Task[(List[Reminder], Int)] =
    db.transact("reminders") {
      val noWishes =
        sql"""SELECT a.receiver_email, a.receiver_name FROM assignments a
              WHERE a.draw_id = $drawId
                AND NOT EXISTS (SELECT 1 FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.receiver_email AND btrim(w.wishes) <> '')"""
          .query[(String, String)].run().toList.map((email, name) => Reminder("wishes", email, name, None))
      val notBought =
        sql"""SELECT a.giver_email, a.giver_name, a.receiver_name FROM assignments a
              WHERE a.draw_id = $drawId AND a.bought_at IS NULL
                AND EXISTS (SELECT 1 FROM wishes w WHERE w.draw_id = a.draw_id AND w.email = a.receiver_email AND btrim(w.wishes) <> '')"""
          .query[(String, String, String)].run().toList.map((email, name, recipient) => Reminder("buy", email, name, Some(recipient)))
      val (due, skipped) = (noWishes ++ notBought).partition(r =>
        sql"SELECT 1 FROM nudges WHERE draw_id = $drawId AND email = ${r.email} AND kind = ${r.kind} AND sent_at > now() - interval '20 hours'"
          .query[Int].run().isEmpty
      )
      batchUpdate(due)(r => sql"INSERT INTO nudges (draw_id, email, kind) VALUES ($drawId, ${r.email}, ${r.kind})".update)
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
    derives DbCodec

  final case class Reminder(kind: String, email: String, name: String, recipient: Option[String])

  /** Whom to email about a wish list, and whether it's the first one or a change. */
  final case class Tell(giver: String, giverName: String, receiverName: String, first: Boolean)

  enum WishesChange:
    case Unchanged
    case Saved(tell: Option[Tell])

  private val BoughtNow = SqlLiteral("coalesce(bought_at, now())")
  private val BoughtNot = SqlLiteral("NULL")

  /** One of their draws, as [[SantaStore.home]] reads it. */
  private final case class MyDrawRow(
    id: UUID, year: Int, budget: String, recipientName: Option[String], recipientWishes: Option[String],
    recipientUpdatedAt: Option[Instant], bought: Boolean, ownWishes: Option[String], receives: Boolean,
  ) derives DbCodec:
    def myDraw(seasons: Map[String, Season]): MyDraw =
      val recipient = recipientName.map(Recipient(_, recipientWishes.filter(_.trim.nonEmpty), recipientUpdatedAt.map(_.toString)))
      MyDraw(id.toString, year, budget, recipient, bought, ownWishes, receives, seasons.get(id.toString))

  /** A giver's progress in a draw, as [[SantaStore.statuses]] reads it. */
  private final case class PersonRow(name: String, email: String, emailed: Boolean, hasWishes: Boolean, bought: Boolean, wishes: Option[String])
      derives DbCodec:
    def status: PersonStatus = PersonStatus(name, email, emailed, hasWishes, bought, wishes)
