package com.billding.platform.auth

import zio.*

import java.time.Instant
import javax.sql.DataSource

/** One grant: `email` may use `target` ("all", "group:<group>" or "app:<name>"). */
final case class Grant(email: String, target: String, grantedBy: String, grantedAt: Instant)

object Grant:
  private val TargetPattern = "^(all|(group|app):[a-z0-9-]+)$".r
  private val EmailPattern  = "^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$".r

  def normalizeEmail(email: String): String = com.billding.platform.hosting.Emails.canonical(email)

  /** Why a grant can't be stored, if it can't. */
  def problem(email: String, target: String): Option[String] =
    if !EmailPattern.matches(normalizeEmail(email)) then Some("that doesn't look like an email address")
    else if !TargetPattern.matches(target.trim) then Some("the target must be all, group:<name> or app:<name>, in lowercase")
    else None

/** Who may use what. Checked on every request to a members-only app, so revoking works at once. */
trait GrantStore:
  def targetsFor(email: String): Task[Set[String]]
  def all: Task[List[Grant]]
  def add(email: String, target: String, grantedBy: String): Task[Unit]
  def remove(email: String, target: String): Task[Unit]

object GrantStore:
  /** Grants in the `auth` schema of the shared database. */
  final class Postgres(dataSource: DataSource) extends GrantStore:
    private def withConnection[A](stage: String)(f: java.sql.Connection => A): Task[A] =
      ZIO.attemptBlocking {
        val connection = dataSource.getConnection
        try f(connection) finally connection.close()
      }.tapErrorCause(cause =>
        ZIO.logErrorCause("Grant store query failed", cause)
          @@ ZIOAspect.annotated("stage", s"grants-$stage")
      )

    def targetsFor(email: String): Task[Set[String]] =
      withConnection("read") { c =>
        val statement = c.prepareStatement("SELECT target FROM auth.grants WHERE email = ?")
        statement.setString(1, Grant.normalizeEmail(email))
        val rows    = statement.executeQuery()
        val targets = Set.newBuilder[String]
        while rows.next() do targets += rows.getString(1)
        targets.result()
      }

    def all: Task[List[Grant]] =
      withConnection("list") { c =>
        val rows = c.createStatement().executeQuery(
          "SELECT email, target, granted_by, granted_at FROM auth.grants ORDER BY email, target"
        )
        val grants = List.newBuilder[Grant]
        while rows.next() do
          grants += Grant(rows.getString(1), rows.getString(2), rows.getString(3), rows.getTimestamp(4).toInstant)
        grants.result()
      }

    def add(email: String, target: String, grantedBy: String): Task[Unit] =
      withConnection("add") { c =>
        val statement = c.prepareStatement(
          "INSERT INTO auth.grants (email, target, granted_by) VALUES (?, ?, ?) ON CONFLICT (email, target) DO NOTHING"
        )
        statement.setString(1, Grant.normalizeEmail(email))
        statement.setString(2, target.trim)
        statement.setString(3, Grant.normalizeEmail(grantedBy))
        statement.executeUpdate()
        ()
      }

    def remove(email: String, target: String): Task[Unit] =
      withConnection("remove") { c =>
        val statement = c.prepareStatement("DELETE FROM auth.grants WHERE email = ? AND target = ?")
        statement.setString(1, Grant.normalizeEmail(email))
        statement.setString(2, target.trim)
        statement.executeUpdate()
        ()
      }

  /** Tests. */
  def inMemory(initial: Map[String, Set[String]] = Map.empty): UIO[GrantStore] =
    Ref.make(initial.map((email, targets) => Grant.normalizeEmail(email) -> targets)).map { ref =>
      new GrantStore:
        def targetsFor(email: String) = ref.get.map(_.getOrElse(Grant.normalizeEmail(email), Set.empty))
        def all = ref.get.map(_.toList.flatMap((email, targets) => targets.toList.map(Grant(email, _, "test", Instant.EPOCH))))
        def add(email: String, target: String, grantedBy: String) =
          ref.update(m => m.updated(Grant.normalizeEmail(email), m.getOrElse(Grant.normalizeEmail(email), Set.empty) + target))
        def remove(email: String, target: String) =
          ref.update(m => m.updatedWith(Grant.normalizeEmail(email))(_.map(_ - target)))
    }
