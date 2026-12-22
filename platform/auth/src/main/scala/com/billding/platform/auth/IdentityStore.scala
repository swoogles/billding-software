package com.billding.platform.auth

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.db.Pg.given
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
    private val db = Sql(dataSource, "identities")

    def locationDevice(email: String): Task[Option[String]] =
      db.connect("location-device")(sql"SELECT device_hash FROM auth.location_device WHERE email = $email".query[String].run().headOption)

    def setLocationDevice(email: String, device: Option[String]): Task[Unit] =
      db.connect("location-device-save") {
        device match
          case None => sql"DELETE FROM auth.location_device WHERE email = $email".update.run()
          case Some(hash) =>
            sql"""INSERT INTO auth.location_device(email, device_hash) VALUES ($email, $hash)
                  ON CONFLICT (email) DO UPDATE SET device_hash = EXCLUDED.device_hash""".update.run()
      }.unit

    def record(identity: VerifiedIdentity): Task[Unit] =
      db.connect("record") {
        sql"""INSERT INTO auth.identities (provider, subject, email, login, name)
              VALUES (${identity.provider}, ${identity.subject}, ${Grant.normalizeEmail(identity.email)}, ${identity.login}, ${identity.name})
              ON CONFLICT (provider, subject) DO UPDATE SET email = EXCLUDED.email, login = EXCLUDED.login,
                name = coalesce(EXCLUDED.name, auth.identities.name), last_seen = now()""".update.run()
      }.unit

    def githubLogin(email: String): Task[Option[String]] =
      db.connect("github-login") {
        sql"""SELECT login FROM auth.identities WHERE email = ${Grant.normalizeEmail(email)} AND provider = 'github' AND login IS NOT NULL
              ORDER BY last_seen DESC LIMIT 1""".query[String].run().headOption
      }

    def name(email: String): Task[Option[String]] =
      db.connect("name") {
        sql"SELECT name FROM auth.identities WHERE email = ${Grant.normalizeEmail(email)} AND name IS NOT NULL ORDER BY last_seen DESC LIMIT 1"
          .query[String].run().headOption
      }

    override def loginAndName(email: String): Task[(Option[String], Option[String])] =
      db.connect("login-and-name") {
        sql"""SELECT (array_agg(login ORDER BY last_seen DESC) FILTER (WHERE provider = 'github' AND login IS NOT NULL))[1],
                     (array_agg(name ORDER BY last_seen DESC) FILTER (WHERE name IS NOT NULL))[1]
              FROM auth.identities WHERE email = ${Grant.normalizeEmail(email)}""".query[(Option[String], Option[String])].run()
          .headOption.getOrElse((None, None))
      }

    def people: Task[List[Person]] =
      db.connect("people") {
        sql"""SELECT email, array_agg(DISTINCT provider),
                     (array_agg(login ORDER BY last_seen DESC) FILTER (WHERE provider = 'github' AND login IS NOT NULL))[1],
                     max(last_seen)
              FROM auth.identities GROUP BY email ORDER BY max(last_seen) DESC"""
          .query[(String, List[String], Option[String], Instant)].run().toList
          .map((email, methods, login, lastSeen) => Person(email, methods.toSet, login, lastSeen))
      }

    def requestAccess(email: String, app: String): Task[Unit] =
      db.connect("request-access") {
        sql"""INSERT INTO auth.access_requests (email, app) VALUES (${Grant.normalizeEmail(email)}, $app)
              ON CONFLICT (email, app) DO UPDATE SET requested_at = now()""".update.run()
      }.unit

    def requests: Task[List[AccessRequest]] =
      db.connect("requests") {
        sql"SELECT email, app, requested_at FROM auth.access_requests ORDER BY requested_at DESC".query[(String, String, Instant)].run().toList
          .map(AccessRequest(_, _, _))
      }

    override def known(email: String): Task[Boolean] =
      db.connect("known")(sql"SELECT 1 FROM auth.identities WHERE email = ${Grant.normalizeEmail(email)} LIMIT 1".query[Int].run().nonEmpty)

    def dismissRequest(email: String, app: String): Task[Unit] =
      db.connect("dismiss-request") {
        sql"DELETE FROM auth.access_requests WHERE email = ${Grant.normalizeEmail(email)} AND app = $app".update.run()
      }.unit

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
