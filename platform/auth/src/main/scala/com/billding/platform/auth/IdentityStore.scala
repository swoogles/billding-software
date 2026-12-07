package com.billding.platform.auth

import zio.*

import javax.sql.DataSource

/** The accounts each person (a verified email) has signed in with. */
trait IdentityStore:
  def record(identity: VerifiedIdentity): Task[Unit]

  /** The GitHub login of the account this person signed in with most recently, if any. */
  def githubLogin(email: String): Task[Option[String]]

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

  /** Tests and dev login. */
  def inMemory(initial: List[VerifiedIdentity] = Nil): UIO[IdentityStore] =
    Ref.make(initial.reverse).map { ref =>
      new IdentityStore:
        def record(identity: VerifiedIdentity) =
          ref.update(all => identity.copy(email = Grant.normalizeEmail(identity.email)) ::
            all.filterNot(i => i.provider == identity.provider && i.subject == identity.subject))
        def githubLogin(email: String) =
          ref.get.map(_.find(i => i.email == Grant.normalizeEmail(email) && i.provider == "github").flatMap(_.login))
    }
