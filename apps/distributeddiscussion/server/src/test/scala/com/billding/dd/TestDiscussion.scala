package com.billding.dd

import com.augustnagro.magnum.*
import com.billding.dd.db.*
import com.billding.platform.testkit.TestDatabase
import zio.*

import java.time.Instant
import java.util.UUID
import javax.sql.DataSource

/** Two discussions between Ann and Bob, in a throwaway database. */
final case class TestDiscussion(ds: DataSource, ann: UUID, bob: UUID, id: UUID, other: UUID):
  /** As if this many seconds had gone by for every turn and rest. */
  def later(seconds: Double): Task[Unit] =
    ZIO.attemptBlocking(connect(ds) {
      sql"UPDATE sticks SET since = since - make_interval(secs => $seconds), expires_at = expires_at - make_interval(secs => $seconds)".update.run()
      sql"UPDATE cooldowns SET until = until - make_interval(secs => $seconds)".update.run()
    }).unit

object TestDiscussion:
  val make: ZIO[Scope, Throwable, TestDiscussion] =
    for
      ds   <- TestDatabase.pool(DistributedDiscussionApp.Schema)
      ann  <- ParticipantRepoLive(ds).findOrCreate("ann@example.com", "Ann")
      bob  <- ParticipantRepoLive(ds).findOrCreate("bob@example.com", "Bob")
      List(a, b) = List.fill(2)(UUID.randomUUID()): @unchecked
      _    <- ZIO.foreachDiscard(List(a, b))(id => DiscussionRepoLive(ds).create(DiscussionRow(id, "Snow", ann.id, 600, "open", None, false, Instant.now(), None)))
    yield TestDiscussion(ds, ann.id, bob.id, a, b)
