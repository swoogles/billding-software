package com.billding.platform.auth

import com.billding.platform.text.*
import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.db.Pg.given
import zio.*

import java.time.Instant
import javax.sql.DataSource

/** One grant: `email` may use `target` ("all", "group:<group>" or "app:<name>"). */
final case class Grant(email: String, target: String, grantedBy: String, grantedAt: Instant)

/** Who gets into an app, as set by an admin: anyone signed in, or people in `groups`. Admins and
  * people granted the app or everything get in either way.
  */
final case class Policy(anyone: Boolean, groups: Set[String])

object Grant:
  private val TargetPattern = "^(all|(group|app):[a-z0-9-]+)$".r

  def normalizeEmail(email: String): String = com.billding.platform.hosting.Emails.canonical(email)

  /** Why a grant can't be stored, if it can't. */
  def problem(email: String, target: String): Option[String] =
    if !EmailAddress.looksValid(email) then Some("that doesn't look like an email address")
    else if !TargetPattern.matches(target.trim) then Some("the target must be all, group:<name> or app:<name>, in lowercase")
    else None

/** Who may use what. Checked on every request to a members-only app, so revoking works at once. */
trait GrantStore:
  def targetsFor(email: String): Task[Set[String]]
  def all: Task[List[Grant]]
  /** What an admin set for `app`; None leaves it to the app's own `access`. */
  def policy(app: String): Task[Option[Policy]]
  def add(email: String, target: String, grantedBy: String): Task[Unit]
  def remove(email: String, target: String): Task[Unit]

object GrantStore:
  /** Grants in the `auth` schema of the shared database. */
  final class Postgres(dataSource: DataSource) extends GrantStore:
    private val db = Sql(dataSource, "grants")

    def targetsFor(email: String): Task[Set[String]] =
      db.connect("read")(sql"SELECT target FROM auth.grants WHERE email = ${Grant.normalizeEmail(email)}".query[String].run().toSet)

    def all: Task[List[Grant]] =
      db.connect("list") {
        sql"SELECT email, target, granted_by, granted_at FROM auth.grants ORDER BY email, target".query[(String, String, String, Instant)].run()
          .toList.map(Grant(_, _, _, _))
      }

    def policy(app: String): Task[Option[Policy]] =
      db.connect("policy") {
        sql"SELECT anyone, groups FROM auth.app_policies WHERE app = $app".query[(Boolean, List[String])].run()
          .headOption.map((anyone, groups) => Policy(anyone, groups.toSet))
      }

    def add(email: String, target: String, grantedBy: String): Task[Unit] =
      db.connect("add") {
        sql"""INSERT INTO auth.grants (email, target, granted_by)
              VALUES (${Grant.normalizeEmail(email)}, ${target.trim}, ${Grant.normalizeEmail(grantedBy)})
              ON CONFLICT (email, target) DO NOTHING""".update.run()
      }.unit

    def remove(email: String, target: String): Task[Unit] =
      db.connect("remove")(sql"DELETE FROM auth.grants WHERE email = ${Grant.normalizeEmail(email)} AND target = ${target.trim}".update.run()).unit

  /** Tests. */
  def inMemory(initial: Map[String, Set[String]] = Map.empty, policies: Map[String, Policy] = Map.empty): UIO[GrantStore] =
    Ref.make(initial.map((email, targets) => Grant.normalizeEmail(email) -> targets)).map { ref =>
      new GrantStore:
        def targetsFor(email: String) = ref.get.map(_.getOrElse(Grant.normalizeEmail(email), Set.empty))
        def all = ref.get.map(_.toList.flatMap((email, targets) => targets.toList.map(Grant(email, _, "test", Instant.EPOCH))))
        def policy(app: String) = ZIO.succeed(policies.get(app))
        def add(email: String, target: String, grantedBy: String) =
          ref.update(m => m.updated(Grant.normalizeEmail(email), m.getOrElse(Grant.normalizeEmail(email), Set.empty) + target))
        def remove(email: String, target: String) =
          ref.update(m => m.updatedWith(Grant.normalizeEmail(email))(_.map(_ - target)))
    }
