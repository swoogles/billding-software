package com.billding.dance

import com.billding.platform.text.*
import com.billding.platform.push.Vault
import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import zio.*
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import javax.sql.DataSource

/** One organizer, three independent calendars. Store the publisher refresh token encrypted;
  * neither subscriber access nor the one-time sharing permission is needed to sync events.
  */
private[dance] final class GooglePublisher(ds: DataSource, google: GoogleCalendar, secret: String, lock: Semaphore):
  private val db = Sql(ds, "dance")
  private val feeds = List(Set(Butte.Uprising), Set(Butte.Disco), Set(Butte.Uprising, Butte.Disco))
    .flatMap(CalendarFeed.forPieces)
  // The empty label: tokens saved before this used Vault were sealed without one, and must still open.
  private val vault = Vault(Hash.hmac(secret.getBytes(UTF_8), "dance/google-publisher/v1"))
  private[dance] def encrypt(token: String): String = Base64.getEncoder.encodeToString(vault.seal("", token.getBytes(UTF_8)))
  private[dance] def decrypt(value: String): String = String(vault.open("", Base64.getDecoder.decode(value)), UTF_8)

  def read: Task[Map[String, String]] = db.connect("google-status") {
    sql"SELECT name, value FROM google_calendars".query[(String, String)].run().toMap
  }

  private def save(name: String, value: String): Task[Unit] = db.connect("google-save") {
    sql"INSERT INTO google_calendars (name, value) VALUES ($name, $value) ON CONFLICT (name) DO UPDATE SET value = EXCLUDED.value".update.run()
  }.unit

  def ready(state: Map[String, String]): Boolean =
    state.contains("refresh") && feeds.forall(f => state.contains(f.file))

  def published(state: Map[String, String]): Set[String] =
    feeds.filter(f => state.get(f.file).exists(id => state.get("public/" + f.file).contains(id))).map(_.file).toSet

  /** Persist IDs immediately so retries after partial setup resume with the same calendars. */
  private def reconcile(access: String, state: Map[String, String]): Task[Unit] =
    ZIO.foreachDiscard(feeds) { feed =>
      val calendar = state.get(feed.file) match
        case Some(id) => ZIO.succeed(id)
        case None => google.create(access, feed).tap(id => save(feed.file, id))
      calendar.flatMap(id => google.sync(access, id, feed))
    }

  def connect(token: GoogleCalendar.Token): Task[Unit] = lock.withPermit {
    for
      refresh <- ZIO.fromOption(token.refresh.filter(_.nonEmpty)).orElseFail(GoogleCalendar.Failed(403))
      state <- read
      // Before replacing an existing credential, check that it can reach our calendars.
      _ <- reconcile(token.access, state)
      _ <- save("refresh", encrypt(refresh))
    yield ()
  }

  def publish(access: String): Task[Unit] = lock.withPermit {
    read.flatMap { state =>
      val live = published(state)
      ZIO.fail(GoogleCalendar.Failed(409)).unless(ready(state)) *>
        ZIO.foreachDiscard(feeds.filterNot(f => live(f.file))) { f =>
          google.publish(access, state(f.file)) *> save("public/" + f.file, state(f.file))
        }
    }
  }

  def sync: Task[Unit] = lock.withPermit {
    read.flatMap { state =>
      ZIO.foreachDiscard(state.get("refresh")) { encrypted =>
        ZIO.attempt(decrypt(encrypted)).flatMap(google.refresh).flatMap(reconcile(_, state))
      }
    }
  }
