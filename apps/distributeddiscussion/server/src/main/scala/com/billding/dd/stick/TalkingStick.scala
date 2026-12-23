package com.billding.dd.stick

import com.augustnagro.magnum.*
import com.billding.platform.db.Pg.given
import com.billding.platform.db.Sql
import zio.*

import java.time.Instant
import java.util.UUID
import javax.sql.DataSource

final case class StickState(heldBy: Option[UUID], recording: Boolean)

/** One talking stick per discussion: claim it, start recording within the claim timeout, release
  * it. Holds expire on their own, so a closed tab never keeps the stick. Cooldowns keep one person
  * from talking again straight away.
  *
  * Kept in the database, by its clock, as the Blood version hands out the same sticks.
  */
final class TalkingStick(ds: DataSource):
  import TalkingStick.*
  private val db = Sql(ds, "discuss")

  /** Right(when) if the caller now holds the stick (or already did), else Left(holder). */
  def claim(discussion: UUID, caller: UUID): Task[Either[UUID, Instant]] =
    db.transact("stick-claim") {
      val until = ClaimTimeout.toSeconds.toInt
      val got = sql"""
        INSERT INTO sticks (discussion_id, holder, recording, since, expires_at)
        VALUES ($discussion, $caller, false, now(), now() + make_interval(secs => $until))
        ON CONFLICT (discussion_id) DO UPDATE
          SET holder = excluded.holder, recording = false, since = excluded.since, expires_at = excluded.expires_at
          WHERE sticks.expires_at <= now()
        RETURNING since""".query[Instant].run().headOption
      got.toRight(()).left.map { _ =>
        sql"SELECT holder, since FROM sticks WHERE discussion_id = $discussion".query[(UUID, Instant)].run().head
      } match
        case Right(since)                              => Right(since)
        case Left((holder, since)) if holder == caller => Right(since)
        case Left((holder, _))                         => Left(holder)
    }

  /** Whether the caller's claim became a recording. False if they didn't hold it, or it expired. */
  def startRecording(discussion: UUID, caller: UUID): Task[Boolean] =
    db.connect("stick-start") {
      val until = MaxRecording.toSeconds.toInt
      sql"""UPDATE sticks SET recording = true, since = now(), expires_at = now() + make_interval(secs => $until)
            WHERE discussion_id = $discussion AND holder = $caller AND NOT recording AND expires_at > now()""".update.run() == 1
    }

  /** Frees the stick, if the caller holds it. */
  def release(discussion: UUID, caller: UUID): Task[Unit] =
    db.connect("stick-release")(sql"DELETE FROM sticks WHERE discussion_id = $discussion AND holder = $caller".update.run()).unit

  def getState(discussion: UUID): Task[StickState] =
    db.connect("stick-state") {
      sql"SELECT holder, recording FROM sticks WHERE discussion_id = $discussion AND expires_at > now()".query[(UUID, Boolean)].run()
        .headOption.fold(StickState(None, false))((holder, recording) => StickState(Some(holder), recording))
    }

  /** Seconds left on the caller's cooldown, if any. The last partial second still counts. */
  def isOnCooldown(discussion: UUID, caller: UUID): Task[Option[Int]] =
    db.connect("stick-cooldown") {
      sql"""SELECT ceil(extract(epoch FROM until - now()))::int FROM cooldowns
            WHERE discussion_id = $discussion AND participant_id = $caller AND until > now()""".query[Int].run().headOption
    }

  def setCooldown(discussion: UUID, caller: UUID, seconds: Int): Task[Unit] =
    db.connect("stick-rest") {
      sql"""INSERT INTO cooldowns (discussion_id, participant_id, until)
            VALUES ($discussion, $caller, now() + make_interval(secs => $seconds))
            ON CONFLICT (discussion_id, participant_id) DO UPDATE SET until = excluded.until""".update.run()
    }.unit

  /** A text that differs after any change to the stick or the recordings, whichever version made it (see LiveUpdates). */
  def look(discussion: UUID): Task[String] =
    db.connect("look") {
      sql"""SELECT md5(concat_ws('/',
              (SELECT xmin || ' ' || (expires_at > now()) FROM sticks WHERE discussion_id = $discussion),
              (SELECT string_agg(id || ' ' || xmin, ',' ORDER BY id) FROM segments WHERE discussion_id = $discussion)))""".query[String].run().head
    }

object TalkingStick:
  val ClaimTimeout: Duration = 5.seconds
  val MaxRecording: Duration = 30.seconds

  val layer: URLayer[DataSource, TalkingStick] = ZLayer.fromFunction(TalkingStick(_))
