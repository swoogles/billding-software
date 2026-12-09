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

  /** The GitHub login of the account this person signed in with most recently, if any. */
  def githubLogin(email: String): Task[Option[String]]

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
    private def withConnection[A](stage: String)(f: java.sql.Connection => A): Task[A] =
      ZIO.attemptBlocking {
        val connection = dataSource.getConnection
        try f(connection) finally connection.close()
      }.tapErrorCause(cause => ZIO.logErrorCause("Identity store query failed", cause) @@ ZIOAspect.annotated("stage", s"identities-$stage"))

    def record(identity: VerifiedIdentity): Task[Unit] =
      withConnection("record") { c =>
        val statement = c.prepareStatement(
          """INSERT INTO auth.identities (provider, subject, email, login) VALUES (?, ?, ?, ?)
            |ON CONFLICT (provider, subject) DO UPDATE SET email = EXCLUDED.email, login = EXCLUDED.login, last_seen = now()""".stripMargin
        )
        statement.setString(1, identity.provider)
        statement.setString(2, identity.subject)
        statement.setString(3, Grant.normalizeEmail(identity.email))
        statement.setString(4, identity.login.orNull)
        statement.executeUpdate()
        ()
      }

    def githubLogin(email: String): Task[Option[String]] =
      withConnection("github-login") { c =>
        val statement = c.prepareStatement(
          "SELECT login FROM auth.identities WHERE email = ? AND provider = 'github' AND login IS NOT NULL ORDER BY last_seen DESC LIMIT 1"
        )
        statement.setString(1, Grant.normalizeEmail(email))
        val rows = statement.executeQuery()
        Option.when(rows.next())(rows.getString(1))
      }

    def people: Task[List[Person]] =
      withConnection("people") { c =>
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
      withConnection("request-access") { c =>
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
      withConnection("requests") { c =>
        val rows = c.createStatement().executeQuery(
          "SELECT email, app, requested_at FROM auth.access_requests ORDER BY requested_at DESC"
        )
        val requests = List.newBuilder[AccessRequest]
        while rows.next() do requests += AccessRequest(rows.getString(1), rows.getString(2), rows.getTimestamp(3).toInstant)
        requests.result()
      }

    override def known(email: String): Task[Boolean] =
      withConnection("known") { c =>
        val q = c.prepareStatement("SELECT 1 FROM auth.identities WHERE email = ? LIMIT 1")
        q.setString(1, Grant.normalizeEmail(email))
        q.executeQuery().next()
      }

    def dismissRequest(email: String, app: String): Task[Unit] =
      withConnection("dismiss-request") { c =>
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
    yield new IdentityStore:
      def record(identity: VerifiedIdentity) =
        Clock.instant.flatMap(now =>
          ref.update(all => (identity.copy(email = Grant.normalizeEmail(identity.email)) -> now) ::
            all.filterNot((i, _) => i.provider == identity.provider && i.subject == identity.subject))
        )
      def githubLogin(email: String) =
        ref.get.map(_.collectFirst { case (i, _) if i.email == Grant.normalizeEmail(email) && i.provider == "github" => i.login }.flatten)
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
