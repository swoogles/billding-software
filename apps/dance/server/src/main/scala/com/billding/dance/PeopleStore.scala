package com.billding.dance

import zio.*

import java.sql.Connection
import javax.sql.DataSource

/** Each person's picks (a Prefs document) in the `dance` schema, by email. */
final class PeopleStore(ds: DataSource):
  private def withConnection[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause => ZIO.logErrorCause("Dance query failed", cause) @@ ZIOAspect.annotated("stage", s"dance-$stage"))

  def get(email: String): Task[Option[String]] =
    withConnection("get") { c =>
      val q = c.prepareStatement("SELECT body::text FROM people WHERE email = ?")
      q.setString(1, email)
      val rs = q.executeQuery()
      Option.when(rs.next())(rs.getString(1))
    }

  def put(email: String, body: String): Task[Unit] =
    withConnection("put") { c =>
      val q = c.prepareStatement(
        "INSERT INTO people (email, body) VALUES (?, ?::jsonb) ON CONFLICT (email) DO UPDATE SET body = EXCLUDED.body, updated_at = now()")
      q.setString(1, email); q.setString(2, body)
      q.executeUpdate(): Unit
    }
