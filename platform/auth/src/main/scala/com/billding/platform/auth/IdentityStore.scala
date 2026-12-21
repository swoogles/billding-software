package com.billding.platform.auth

import zio.*

import java.time.Instant
import javax.sql.DataSource

/** Someone who has signed in, however many ways. */
final case class Person(email: String, methods: Set[String], githubLogin: Option[String], lastSeen: Instant)

/** Someone signed in whom an app's gate turned away, and when they last tried. */
final case class AccessRequest(email: String, app: String, requestedAt: Instant)

/** The accounts each person (a verified email) has signed in with, and what they've asked for. */
trait IdentityStore:
  def record(identity: VerifiedIdentity): Task[Unit]

  /** Hash of the browser chosen to refresh this account's location until revoked. */
  def locationDevice(email: String): Task[Option[String]]
  def setLocationDevice(email: String, device: Option[String]): Task[Unit]

  /** The GitHub login of the account this person signed in with most recently, if any. */
  def githubLogin(email: String): Task[Option[String]]

  /** The name this person goes by, from the account they signed in with most recently that
    * gives one (GitHub's profile name).
    */
  def name(email: String): Task[Option[String]]

  /** Both, for the gate on every request: (GitHub login, name). */
  def loginAndName(email: String): Task[(Option[String], Option[String])] = githubLogin(email).zipPar(name(email))

  /** Everyone who has signed in, most recently seen first. */
  def people: Task[List[Person]]

  /** Whether this address has ever signed in (with Google or GitHub). */
  def known(email: String): Task[Boolean] = people.map(_.exists(_.email == Grant.normalizeEmail(email)))

  /** Notes that `email` was turned away from `app` (again: the time moves to now). */
  def requestAccess(email: String, app: String): Task[Unit]

  def requests: Task[List[AccessRequest]]

  def dismissRequest(email: String, app: String): Task[Unit]

object IdentityStore:
  final class Postgres(dataSource: DataSource) extends IdentityStore:
    private val db = com.billding.platform.db.Sql(dataSource, "identities")

    def locationDevice(email: String): Task[Option[String]] =
      db("location-device") { c =>
        val q = c.prepareStatement("SELECT device_hash FROM auth.location_device WHERE email = ?")
        q.setString(1, email)
        val row = q.executeQuery()
        Option.when(row.next())(row.getString(1))
      }

    def setLocationDevice(email: String, device: Option[String]): Task[Unit] =
      db("location-device-save") { c =>
        val q = c.prepareStatement(if device.isEmpty then "DELETE FROM auth.location_device WHERE email = ?"
          else """INSERT INTO auth.location_device(email, device_hash) VALUES (?, ?)
                  ON CONFLICT (email) DO UPDATE SET device_hash = EXCLUDED.device_hash""")
        q.setString(1, email)
        device.foreach(q.setString(2, _))
        q.executeUpdate()
        ()
      }

    def record(identity: VerifiedIdentity): Task[Unit] =
      db("record") { c =>
        val statement = c.prepareStatement(
          """INSERT INTO auth.identities (provider, subject, email, login, name) VALUES (?, ?, ?, ?, ?)
            |ON CONFLICT (provider, subject) DO UPDATE SET email = EXCLUDED.email, login = EXCLUDED.login,
            |  name = coalesce(EXCLUDED.name, auth.identities.name), last_seen = now()""".stripMargin
        )
        statement.setString(1, identity.provider)
        statement.setString(2, identity.subject)
        statement.setString(3, Grant.normalizeEmail(identity.email))
        statement.setString(4, identity.login.orNull)
        statement.setString(5, identity.name.orNull)
        statement.executeUpdate()
        ()
      }

    def githubLogin(email: String): Task[Option[String]] =
      db("github-login") { c =>
        val statement = c.prepareStatement(
          "SELECT login FROM auth.identities WHERE email = ? AND provider = 'github' AND login IS NOT NULL ORDER BY last_seen DESC LIMIT 1"
        )
        statement.setString(1, Grant.normalizeEmail(email))
        val rows = statement.executeQuery()
        Option.when(rows.next())(rows.getString(1))
      }

    def name(email: String): Task[Option[String]] =
      db("name") { c =>
        val statement = c.prepareStatement(
          "SELECT name FROM auth.identities WHERE email = ? AND name IS NOT NULL ORDER BY last_seen DESC LIMIT 1"
        )
        statement.setString(1, Grant.normalizeEmail(email))
        val rows = statement.executeQuery()
        Option.when(rows.next())(rows.getString(1))
      }

    override def loginAndName(email: String): Task[(Option[String], Option[String])] =
      db("login-and-name") { c =>
        val statement = c.prepareStatement(
          """SELECT (array_agg(login ORDER BY last_seen DESC) FILTER (WHERE provider = 'github' AND login IS NOT NULL))[1],
            |       (array_agg(name ORDER BY last_seen DESC) FILTER (WHERE name IS NOT NULL))[1]
            |FROM auth.identities WHERE email = ?""".stripMargin
        )
        statement.setString(1, Grant.normalizeEmail(email))
        val rows = statement.executeQuery()
        if rows.next() then (Option(rows.getString(1)), Option(rows.getString(2))) else (None, None)
      }

    def people: Task[List[Person]] =
      db("people") { c =>
        val rows = c.createStatement().executeQuery(
          """SELECT email, array_agg(DISTINCT provider),
            |       (array_agg(login ORDER BY last_seen DESC) FILTER (WHERE provider = 'github' AND login IS NOT NULL))[1],
            |       max(last_seen)
            |FROM auth.identities GROUP BY email ORDER BY max(last_seen) DESC""".stripMargin
        )
        val people = List.newBuilder[Person]
        while rows.next() do
          val methods = rows.getArray(2).getArray.asInstanceOf[Array[AnyRef]].map(_.toString).toSet
          people += Person(rows.getString(1), methods, Option(rows.getString(3)), rows.getTimestamp(4).toInstant)
        people.result()
      }

    def requestAccess(email: String, app: String): Task[Unit] =
      db("request-access") { c =>
        val statement = c.prepareStatement(
          """INSERT INTO auth.access_requests (email, app) VALUES (?, ?)
            |ON CONFLICT (email, app) DO UPDATE SET requested_at = now()""".stripMargin
        )
        statement.setString(1, Grant.normalizeEmail(email))
        statement.setString(2, app)
        statement.executeUpdate()
        ()
      }

    def requests: Task[List[AccessRequest]] =
      db("requests") { c =>
        val rows = c.createStatement().executeQuery(
          "SELECT email, app, requested_at FROM auth.access_requests ORDER BY requested_at DESC"
        )
        val requests = List.newBuilder[AccessRequest]
        while rows.next() do requests += AccessRequest(rows.getString(1), rows.getString(2), rows.getTimestamp(3).toInstant)
        requests.result()
      }

    override def known(email: String): Task[Boolean] =
      db("known") { c =>
        val q = c.prepareStatement("SELECT 1 FROM auth.identities WHERE email = ? LIMIT 1")
        q.setString(1, Grant.normalizeEmail(email))
        q.executeQuery().next()
      }

    def dismissRequest(email: String, app: String): Task[Unit] =
      db("dismiss-request") { c =>
        val statement = c.prepareStatement("DELETE FROM auth.access_requests WHERE email = ? AND app = ?")
        statement.setString(1, Grant.normalizeEmail(email))
        statement.setString(2, app)
        statement.executeUpdate()
        ()
      }

  /** Tests and dev login. */
  def inMemory(initial: List[VerifiedIdentity] = Nil): UIO[IdentityStore] =
    for
      ref  <- Ref.make(initial.reverse.map(_ -> Instant.EPOCH))
      reqs <- Ref.make(List.empty[AccessRequest])
      devices <- Ref.make(Map.empty[String, String])
    yield new IdentityStore:
      def locationDevice(email: String) = devices.get.map(_.get(email))
      def setLocationDevice(email: String, device: Option[String]) =
        devices.update(m => device.fold(m - email)(value => m.updated(email, value)))
      def record(identity: VerifiedIdentity) =
        Clock.instant.flatMap(now =>
          ref.update(all => (identity.copy(email = Grant.normalizeEmail(identity.email)) -> now) ::
            all.filterNot((i, _) => i.provider == identity.provider && i.subject == identity.subject))
        )
      def githubLogin(email: String) =
        ref.get.map(_.collectFirst { case (i, _) if i.email == Grant.normalizeEmail(email) && i.provider == "github" => i.login }.flatten)
      def name(email: String) =
        ref.get.map(_.collectFirst { case (i, _) if i.email == Grant.normalizeEmail(email) && i.name.isDefined => i.name }.flatten)
      def people =
        ref.get.map(_.groupBy(_._1.email).toList.map { (email, seen) =>
          Person(email, seen.map(_._1.provider).toSet, seen.collectFirst { case (i, _) if i.provider == "github" => i.login }.flatten,
            seen.map(_._2).max)
        }.sortBy(_.lastSeen).reverse)
      def requestAccess(email: String, app: String) =
        Clock.instant.flatMap(now =>
          reqs.update(all => AccessRequest(Grant.normalizeEmail(email), app, now) :: all.filterNot(r => r.email == Grant.normalizeEmail(email) && r.app == app))
        )
      def requests = reqs.get
      def dismissRequest(email: String, app: String) =
        reqs.update(_.filterNot(r => r.email == Grant.normalizeEmail(email) && r.app == app))
