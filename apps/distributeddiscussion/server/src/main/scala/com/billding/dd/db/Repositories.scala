package com.billding.dd.db

import zio.*
import com.augustnagro.magnum.*
import com.billding.platform.db.Pg.given
import java.util.UUID
import java.time.Instant
import javax.sql.DataSource

// DB entity classes (match table structure)
case class ParticipantRow(
  id: UUID,
  email: String,  // as the host's sign-in verified it
  displayName: Option[String],
  createdAt: Instant,
) derives DbCodec

case class InviteLinkRow(
  id: UUID,
  discussionId: UUID,
  createdBy: UUID,
  token: String,
  createdAt: Instant,
) derives DbCodec

case class DiscussionRow(
  id: UUID,
  topic: String,
  creatorId: UUID,
  targetDurationSeconds: Int,
  status: String,
  scheduledStart: Option[Instant],
  isLocked: Boolean,
  createdAt: Instant,
  closedAt: Option[Instant],
) derives DbCodec

case class SegmentRow(
  id: UUID,
  discussionId: UUID,
  participantId: UUID,
  durationSeconds: Double,
  storageKey: String,
  createdAt: Instant,
  /** waiting, ready or raw: see V3__shared_turns.sql. */
  state: String,
) derives DbCodec

// Repositories
trait ParticipantRepo:
  def findById(id: UUID): Task[Option[ParticipantRow]]
  def findByEmail(email: String): Task[Option[ParticipantRow]]
  /** The participant for a signed-in email, created with `displayName` on their first visit. */
  def findOrCreate(email: String, displayName: String): Task[ParticipantRow]
  def create(row: ParticipantRow): Task[Unit]
  def updateDisplayName(id: UUID, displayName: String): Task[Unit]

trait DiscussionRepo:
  def findById(id: UUID): Task[Option[DiscussionRow]]
  def findByParticipant(participantId: UUID): Task[List[DiscussionRow]]
  def create(row: DiscussionRow): Task[Unit]
  def updateStatus(id: UUID, status: String): Task[Unit]

trait SegmentRepo:
  def findByDiscussion(discussionId: UUID): Task[List[SegmentRow]]
  def create(row: SegmentRow): Task[Unit]
  def find(id: UUID): Task[Option[SegmentRow]]
  /** Sent, and not cleaned up yet, oldest first. */
  def waiting: Task[List[SegmentRow]]
  def all: Task[List[SegmentRow]]
  /** How one stands once it's been worked on. */
  def settle(id: UUID, state: String, durationSeconds: Double): Task[Unit]

trait InviteLinkRepo:
  def findByToken(token: String): Task[Option[InviteLinkRow]]
  def findByDiscussion(discussionId: UUID): Task[List[InviteLinkRow]]
  def create(row: InviteLinkRow): Task[Unit]

trait DiscussionParticipantRepo:
  def isParticipant(discussionId: UUID, participantId: UUID): Task[Boolean]
  def addParticipant(discussionId: UUID, participantId: UUID): Task[Unit]
  def getParticipants(discussionId: UUID): Task[List[UUID]]
  def getParticipantCount(discussionId: UUID): Task[Int]

// Live implementations
class ParticipantRepoLive(ds: DataSource) extends ParticipantRepo:
  def findById(id: UUID): Task[Option[ParticipantRow]] =
    ZIO.attempt {
      connect(ds) {
        sql"SELECT id, email, display_name, created_at FROM participants WHERE id = $id"
          .query[ParticipantRow]
          .run()
          .headOption
      }
    }

  def findByEmail(email: String): Task[Option[ParticipantRow]] =
    ZIO.attempt {
      connect(ds) {
        sql"SELECT id, email, display_name, created_at FROM participants WHERE email = $email"
          .query[ParticipantRow]
          .run()
          .headOption
      }
    }

  def create(row: ParticipantRow): Task[Unit] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          INSERT INTO participants (id, email, display_name, created_at)
          VALUES (${row.id}, ${row.email}, ${row.displayName}, ${row.createdAt})
        """.update.run()
      }
    }.unit

  def findOrCreate(email: String, displayName: String): Task[ParticipantRow] =
    ZIO.attemptBlocking {
      transact(ds) {
        val fresh = UUID.randomUUID()
        val now   = Instant.now()
        sql"""
          INSERT INTO participants (id, email, display_name, created_at)
          VALUES ($fresh, $email, $displayName, $now)
          ON CONFLICT (email) DO NOTHING
        """.update.run()
        sql"SELECT id, email, display_name, created_at FROM participants WHERE email = $email"
          .query[ParticipantRow].run().head
      }
    }

  def updateDisplayName(id: UUID, displayName: String): Task[Unit] =
    ZIO.attempt {
      connect(ds) {
        sql"UPDATE participants SET display_name = $displayName WHERE id = $id".update.run()
      }
    }.unit

class DiscussionRepoLive(ds: DataSource) extends DiscussionRepo:
  def findById(id: UUID): Task[Option[DiscussionRow]] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          SELECT id, topic, creator_id, target_duration_seconds, status,
                 scheduled_start, is_locked, created_at, closed_at
          FROM discussions WHERE id = $id
        """.query[DiscussionRow].run().headOption
      }
    }

  def findByParticipant(participantId: UUID): Task[List[DiscussionRow]] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          SELECT d.id, d.topic, d.creator_id, d.target_duration_seconds, d.status,
                 d.scheduled_start, d.is_locked, d.created_at, d.closed_at
          FROM discussions d
          JOIN discussion_participants dp ON d.id = dp.discussion_id
          WHERE dp.participant_id = $participantId
          ORDER BY d.created_at DESC
        """.query[DiscussionRow].run().toList
      }
    }

  def create(row: DiscussionRow): Task[Unit] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          INSERT INTO discussions (id, topic, creator_id, target_duration_seconds, status,
                                   scheduled_start, is_locked, created_at, closed_at)
          VALUES (${row.id}, ${row.topic}, ${row.creatorId}, ${row.targetDurationSeconds},
                  ${row.status}, ${row.scheduledStart}, ${row.isLocked},
                  ${row.createdAt}, ${row.closedAt})
        """.update.run()
      }
    }.unit

  def updateStatus(id: UUID, status: String): Task[Unit] =
    ZIO.attempt {
      connect(ds) {
        sql"UPDATE discussions SET status = $status WHERE id = $id".update.run()
      }
    }.unit

class SegmentRepoLive(ds: DataSource) extends SegmentRepo:
  def findByDiscussion(discussionId: UUID): Task[List[SegmentRow]] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          SELECT id, discussion_id, participant_id, duration_seconds, storage_key, created_at, state
          FROM segments
          WHERE discussion_id = $discussionId
          ORDER BY created_at ASC
        """.query[SegmentRow].run().toList
      }
    }

  def create(row: SegmentRow): Task[Unit] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          INSERT INTO segments (id, discussion_id, participant_id, duration_seconds, storage_key, created_at, state)
          VALUES (${row.id}, ${row.discussionId}, ${row.participantId},
                  ${row.durationSeconds}, ${row.storageKey}, ${row.createdAt}, ${row.state})
        """.update.run()
      }
    }.unit

  def find(id: UUID): Task[Option[SegmentRow]] =
    ZIO.attemptBlocking(connect(ds)(
      sql"SELECT id, discussion_id, participant_id, duration_seconds, storage_key, created_at, state FROM segments WHERE id = $id"
        .query[SegmentRow].run().headOption))

  def waiting: Task[List[SegmentRow]] =
    ZIO.attemptBlocking(connect(ds)(
      sql"""SELECT id, discussion_id, participant_id, duration_seconds, storage_key, created_at, state
            FROM segments WHERE state = 'waiting' ORDER BY created_at""".query[SegmentRow].run().toList))

  def all: Task[List[SegmentRow]] =
    ZIO.attemptBlocking(connect(ds)(
      sql"SELECT id, discussion_id, participant_id, duration_seconds, storage_key, created_at, state FROM segments ORDER BY created_at"
        .query[SegmentRow].run().toList))

  def settle(id: UUID, state: String, durationSeconds: Double): Task[Unit] =
    ZIO.attemptBlocking(connect(ds)(
      sql"UPDATE segments SET state = $state, duration_seconds = $durationSeconds WHERE id = $id".update.run())).unit

class InviteLinkRepoLive(ds: DataSource) extends InviteLinkRepo:
  def findByToken(token: String): Task[Option[InviteLinkRow]] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          SELECT id, discussion_id, created_by, token, created_at
          FROM invite_links WHERE token = $token
        """.query[InviteLinkRow].run().headOption
      }
    }

  def findByDiscussion(discussionId: UUID): Task[List[InviteLinkRow]] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          SELECT id, discussion_id, created_by, token, created_at
          FROM invite_links WHERE discussion_id = $discussionId
          ORDER BY created_at DESC
        """.query[InviteLinkRow].run().toList
      }
    }

  def create(row: InviteLinkRow): Task[Unit] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          INSERT INTO invite_links (id, discussion_id, created_by, token, created_at)
          VALUES (${row.id}, ${row.discussionId}, ${row.createdBy}, ${row.token}, ${row.createdAt})
        """.update.run()
      }
    }.unit


class DiscussionParticipantRepoLive(ds: DataSource) extends DiscussionParticipantRepo:
  def isParticipant(discussionId: UUID, participantId: UUID): Task[Boolean] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          SELECT 1 FROM discussion_participants 
          WHERE discussion_id = $discussionId AND participant_id = $participantId
        """.query[Int].run().nonEmpty
      }
    }

  def addParticipant(discussionId: UUID, participantId: UUID): Task[Unit] =
    ZIO.attempt {
      val now = Instant.now()
      connect(ds) {
        sql"""
          INSERT INTO discussion_participants (discussion_id, participant_id, joined_at)
          VALUES ($discussionId, $participantId, $now)
          ON CONFLICT DO NOTHING
        """.update.run()
      }
    }.unit

  def getParticipants(discussionId: UUID): Task[List[UUID]] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          SELECT participant_id FROM discussion_participants WHERE discussion_id = $discussionId
        """.query[UUID].run().toList
      }
    }

  def getParticipantCount(discussionId: UUID): Task[Int] =
    ZIO.attempt {
      connect(ds) {
        sql"""
          SELECT COUNT(*) FROM discussion_participants WHERE discussion_id = $discussionId
        """.query[Int].run().head
      }
    }

// ZIO layers
object Repositories:
  val participantLayer: ZLayer[DataSource, Nothing, ParticipantRepo] =
    ZLayer.fromFunction((ds: DataSource) => ParticipantRepoLive(ds))

  val discussionLayer: ZLayer[DataSource, Nothing, DiscussionRepo] =
    ZLayer.fromFunction((ds: DataSource) => DiscussionRepoLive(ds))

  val segmentLayer: ZLayer[DataSource, Nothing, SegmentRepo] =
    ZLayer.fromFunction((ds: DataSource) => SegmentRepoLive(ds))

  val inviteLinkLayer: ZLayer[DataSource, Nothing, InviteLinkRepo] =
    ZLayer.fromFunction((ds: DataSource) => InviteLinkRepoLive(ds))

  val discussionParticipantLayer: ZLayer[DataSource, Nothing, DiscussionParticipantRepo] =
    ZLayer.fromFunction((ds: DataSource) => DiscussionParticipantRepoLive(ds))
