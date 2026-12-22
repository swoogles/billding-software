package com.billding.platform.push

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import java.nio.charset.StandardCharsets.UTF_8
import javax.sql.DataSource
import scala.util.Try
import zio.*

/** Who gets an app's pushes: one browser subscription per person (turning it on on another phone
  * moves it there), the endpoint sealed in `vault` (label "push:<owner>"). No row means off. The
  * app's migrations create the table:
  * {{{
  * CREATE TABLE push_subscriptions (owner text PRIMARY KEY, endpoint bytea NOT NULL);
  * }}}
  */
final class PushSubscriptions(ds: DataSource, app: String, vault: Vault):
  private val db = Sql(ds, app)

  /** Fails with IllegalArgumentException for an endpoint that isn't a known push service's. */
  def save(owner: String, endpoint: String): Task[Unit] =
    ZIO.fail(IllegalArgumentException("Not a supported push service")).unless(WebPush.valid(endpoint)) *>
      db.connect("push-save") {
        val locked = vault.seal("push:" + owner, endpoint.getBytes(UTF_8))
        sql"INSERT INTO push_subscriptions (owner, endpoint) VALUES ($owner, $locked) ON CONFLICT (owner) DO UPDATE SET endpoint = EXCLUDED.endpoint"
          .update.run()
      }.unit

  def remove(owner: String): Task[Unit] =
    db.connect("push-remove")(sql"DELETE FROM push_subscriptions WHERE owner = $owner".update.run()).unit

  def has(owner: String): Task[Boolean] =
    db.connect("push-has")(sql"SELECT 1 FROM push_subscriptions WHERE owner = $owner".query[Int].run().nonEmpty)

  /** Every subscribed person and their endpoint. A row the vault can't open is skipped. */
  def all: Task[List[(String, String)]] = db.connect("push-all") {
    sql"SELECT owner, endpoint FROM push_subscriptions ORDER BY owner".query[(String, Array[Byte])].run().toList.flatMap((owner, locked) =>
      Try(new String(vault.open("push:" + owner, locked), UTF_8)).toOption.map(owner -> _)
    )
  }

/** Sends one payload-free push to each of some people who have a subscription. `send` is
  * [[WebPush.send]] in production and a fake in tests. A subscription the push service says is
  * gone is forgotten; any other failure is logged (stage `<app>-push`) and the rest still go out.
  *
  * {{{
  * val pusher = Pusher(PushSubscriptions(ds, "myapp", vault), push.send, "myapp")
  * pusher.push(Set("ana@example.com"))   // how many were sent
  * }}}
  */
final class Pusher(val subscriptions: PushSubscriptions, send: String => Task[Unit], app: String):
  def push(to: Set[String]): UIO[Int] =
    subscriptions.all.map(_.filter((owner, _) => to.contains(owner))).flatMap { targets =>
      ZIO.foreach(targets) { (owner, endpoint) =>
        send(endpoint).as(1).catchAll {
          case WebPush.Gone(_) => subscriptions.remove(owner).as(0)
          case e => ZIO.logWarning(s"$app push failed: ${e.getMessage}").as(0)
              @@ ZIOAspect.annotated("stage" -> s"$app-push", "app" -> app, "upstream_error" -> e.getClass.getSimpleName)
        }
      }.map(_.sum)
    }.catchAllCause(cause =>
      ZIO.logWarningCause(s"$app push couldn't read subscriptions", cause).as(0) @@ ZIOAspect.annotated("stage" -> s"$app-push", "app" -> app))
