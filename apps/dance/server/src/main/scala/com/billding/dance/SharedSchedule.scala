package com.billding.dance

import com.augustnagro.magnum.*
import com.billding.platform.db.Pg
import com.billding.platform.db.Sql
import zio.*
import zio.json.*

import javax.sql.DataSource

/** The whole schedule in Butte.scala, as the Blood version of this app reads it: changing a date
  * here and pushing changes it there too. The Blood version reads these names, so keep them.
  */
final case class SharedSchedule(updated: String, official: String, pieces: List[Piece], events: List[Event]) derives JsonCodec

object SharedSchedule:
  private given DbCodec[SharedSchedule] = Pg.jsonb

  val current: SharedSchedule = SharedSchedule(Butte.updated, Butte.links.head.url, Butte.pieces, Butte.events)

  /** Puts it where the Blood version looks. */
  def publish(ds: DataSource, schedule: SharedSchedule = current): Task[Unit] =
    Sql(ds, "dance").connect("schedule-publish") {
      sql"""INSERT INTO schedule (id, body) VALUES (1, $schedule)
            ON CONFLICT (id) DO UPDATE SET body = EXCLUDED.body, updated_at = now()""".update.run()
    }.unit
