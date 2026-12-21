package com.billding.platform.push

import com.billding.platform.db.Sql
import java.nio.charset.StandardCharsets.UTF_8
import javax.sql.DataSource
import scala.util.{Try, Using}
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

  private def run[A](c: java.sql.Connection, sql: String, args: Any*)(f: java.sql.PreparedStatement => A): A =
    Using.resource(c.prepareStatement(sql)) { p =>
      args.zipWithIndex.foreach((a, i) => p.setObject(i + 1, a))
      f(p)
    }

  /** Fails with IllegalArgumentException for an endpoint that isn't a known push service's. */
  def save(owner: String, endpoint: String): Task[Unit] =
    ZIO.fail(IllegalArgumentException("Not a supported push service")).unless(WebPush.valid(endpoint)) *>
      db("push-save") { c =>
        run(c, "INSERT INTO push_subscriptions(owner,endpoint) VALUES(?,?) ON CONFLICT (owner) DO UPDATE SET endpoint=EXCLUDED.endpoint",
          owner, vault.seal("push:" + owner, endpoint.getBytes(UTF_8)))(_.executeUpdate())
      }.unit

  def remove(owner: String): Task[Unit] =
    db("push-remove")(c => run(c, "DELETE FROM push_subscriptions WHERE owner=?", owner)(_.executeUpdate())).unit

  def has(owner: String): Task[Boolean] =
    db("push-has")(c => run(c, "SELECT 1 FROM push_subscriptions WHERE owner=?", owner)(_.executeQuery().next()))

  /** Every subscribed person and their endpoint. A row the vault can't open is skipped. */
  def all: Task[List[(String, String)]] = db("push-all") { c =>
    run(c, "SELECT owner,endpoint FROM push_subscriptions ORDER BY owner") { p =>
      val rs = p.executeQuery()
      val found = List.newBuilder[(String, String)]
      while rs.next() do
        val owner = rs.getString(1)
        Try(new String(vault.open("push:" + owner, rs.getBytes(2)), UTF_8)).foreach(e => found += owner -> e)
      found.result()
    }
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
