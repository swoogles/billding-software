package com.billding.dd.stick

import zio.*
import java.util.UUID
import java.time.Instant

case class StickState(
  discussionId: UUID,
  heldBy: Option[UUID],        // participant ID
  claimedAt: Option[Instant],
  recordingStartedAt: Option[Instant],
)

/** One talking stick per discussion: claim it, start recording within the claim timeout, release
  * it. Holds expire on their own, so a closed tab never keeps the stick. Cooldowns keep one person
  * from talking again straight away.
  */
trait TalkingStick:
  /** Right(claimedAt) if the caller now holds the stick (or already did), else Left(holder). */
  def claim(discussionId: UUID, participantId: UUID): UIO[Either[UUID, Instant]]
  /** Whether the caller's claim became a recording. False if they didn't hold it, or it expired. */
  def startRecording(discussionId: UUID, participantId: UUID): UIO[Boolean]
  /** Frees the stick, if the caller holds it. */
  def release(discussionId: UUID, participantId: UUID): UIO[Unit]
  def getState(discussionId: UUID): UIO[StickState]
  /** Seconds left on the caller's cooldown, if any. */
  def isOnCooldown(discussionId: UUID, participantId: UUID): UIO[Option[Int]]
  def setCooldown(discussionId: UUID, participantId: UUID, seconds: Int): UIO[Unit]

object TalkingStick:
  val ClaimTimeout: Duration = 5.seconds
  val MaxRecording: Duration = 30.seconds

  /** Kept in memory: the host is one JVM, and a stick only matters for seconds, so losing it on a
    * restart costs nothing.
    */
  val inMemory: UIO[TalkingStick] =
    Ref.make(InMemoryTalkingStick.Sticks(Map.empty, Map.empty)).map(InMemoryTalkingStick(_))

  val layer: ULayer[TalkingStick] = ZLayer(inMemory)

final class InMemoryTalkingStick(state: Ref[InMemoryTalkingStick.Sticks]) extends TalkingStick:
  import InMemoryTalkingStick.*
  import TalkingStick.*

  /** Applies `f` to the state with expired entries dropped, atomically. */
  private def modify[A](f: (Instant, Sticks) => (A, Sticks)): UIO[A] =
    Clock.instant.flatMap(now => state.modify(s => f(now, s.withoutExpired(now))))

  def claim(discussionId: UUID, participantId: UUID): UIO[Either[UUID, Instant]] =
    modify { (now, s) =>
      s.holds.get(discussionId) match
        case Some(hold) if hold.holder == participantId => (Right(hold.since), s)
        case Some(hold)                                 => (Left(hold.holder), s)
        case None =>
          (Right(now), s.copy(holds = s.holds.updated(discussionId, Hold(participantId, now, recording = false, now.plus(ClaimTimeout)))))
    }

  def startRecording(discussionId: UUID, participantId: UUID): UIO[Boolean] =
    modify { (now, s) =>
      s.holds.get(discussionId) match
        case Some(hold) if hold.holder == participantId && !hold.recording =>
          (true, s.copy(holds = s.holds.updated(discussionId, Hold(participantId, now, recording = true, now.plus(MaxRecording)))))
        case _ => (false, s)
    }

  def release(discussionId: UUID, participantId: UUID): UIO[Unit] =
    modify { (_, s) =>
      if s.holds.get(discussionId).exists(_.holder == participantId) then ((), s.copy(holds = s.holds - discussionId))
      else ((), s)
    }

  def getState(discussionId: UUID): UIO[StickState] =
    modify { (_, s) =>
      val hold = s.holds.get(discussionId)
      (StickState(
        discussionId = discussionId,
        heldBy = hold.map(_.holder),
        claimedAt = hold.filterNot(_.recording).map(_.since),
        recordingStartedAt = hold.filter(_.recording).map(_.since),
      ), s)
    }

  def isOnCooldown(discussionId: UUID, participantId: UUID): UIO[Option[Int]] =
    modify { (now, s) =>
      val remaining = s.cooldowns.get((discussionId, participantId)).map { until =>
        // Round up, so the last partial second still counts.
        ((until.toEpochMilli - now.toEpochMilli + 999) / 1000).toInt
      }.filter(_ > 0)
      (remaining, s)
    }

  def setCooldown(discussionId: UUID, participantId: UUID, seconds: Int): UIO[Unit] =
    modify((now, s) => ((), s.copy(cooldowns = s.cooldowns.updated((discussionId, participantId), now.plusSeconds(seconds.toLong)))))

object InMemoryTalkingStick:
  final case class Hold(holder: UUID, since: Instant, recording: Boolean, expiresAt: Instant)

  final case class Sticks(holds: Map[UUID, Hold], cooldowns: Map[(UUID, UUID), Instant]):
    def withoutExpired(now: Instant): Sticks =
      Sticks(holds.filter((_, h) => h.expiresAt.isAfter(now)), cooldowns.filter((_, until) => until.isAfter(now)))
