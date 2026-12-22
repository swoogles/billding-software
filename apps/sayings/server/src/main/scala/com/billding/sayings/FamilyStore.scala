package com.billding.sayings

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.db.Pg.given
import com.billding.platform.hosting.Emails
import zio.*

import java.security.SecureRandom
import java.time.{Instant, LocalDate}
import java.util.{Base64, UUID}
import javax.sql.DataSource

final case class Kid(id: UUID, name: String, birthDate: Option[LocalDate]) derives DbCodec
final case class Family(id: UUID, name: String, founding: Boolean, kids: List[Kid])
final case class Member(email: String, joinedAt: Instant) derives DbCodec
final case class Invite(token: String, kind: String, familyId: UUID, familyName: String, createdBy: String, expiresAt: Instant, usedAt: Option[Instant])
    derives DbCodec
final case class FamilyRef(id: UUID, name: String) derives DbCodec

/** Families, their kids and members, invite links, and sharing between families. */
final class FamilyStore(ds: DataSource):
  import FamilyStore.*

  private val db = Sql(ds, "sayings")

  private def kidsOf(familyIds: List[UUID])(using DbCon): Map[UUID, List[Kid]] =
    if familyIds.isEmpty then Map.empty
    else
      sql"""SELECT family_id, id, name, birth_date FROM children WHERE family_id = ANY ($familyIds)
            ORDER BY birth_date NULLS LAST, created_at""".query[(UUID, Kid)].run().toList.groupMap(_._1)(_._2)

  private def withKids(families: List[(UUID, String, Boolean)])(using DbCon): List[Family] =
    val kids = kidsOf(families.map(_._1))
    families.map((id, name, founding) => Family(id, name, founding, kids.getOrElse(id, Nil)))

  /** The families `email` belongs to, oldest membership first. */
  def familiesOf(email: String): Task[List[Family]] =
    db.connect("families") {
      withKids(
        sql"""SELECT f.id, f.name, f.founding FROM families f JOIN members m ON m.family_id = f.id
              WHERE m.email = ${Emails.canonical(email)} ORDER BY m.joined_at, f.name""".query[(UUID, String, Boolean)].run().toList
      )
    }

  def family(id: UUID): Task[Option[Family]] =
    db.connect("family") {
      withKids(sql"SELECT id, name, founding FROM families WHERE id = $id".query[(UUID, String, Boolean)].run().toList).headOption
    }

  def isMember(familyId: UUID, email: String): Task[Boolean] =
    db.connect("is-member") {
      sql"SELECT 1 FROM members WHERE family_id = $familyId AND email = ${Emails.canonical(email)}".query[Int].run().nonEmpty
    }

  def create(name: String, kids: List[(String, Option[LocalDate])], by: String): Task[UUID] =
    db.transact("create-family")(newFamily(name, kids, by))

  private def newFamily(name: String, kids: List[(String, Option[LocalDate])], by: String)(using DbCon): UUID =
    val id = UUID.randomUUID()
    sql"INSERT INTO families (id, name, created_by) VALUES ($id, $name, ${Emails.canonical(by)})".update.run()
    addMember(id, by)
    kids.foreach((n, b) => insertKid(id, n, b))
    id

  private def addMember(familyId: UUID, email: String)(using DbCon): Unit =
    sql"INSERT INTO members (family_id, email) VALUES ($familyId, ${Emails.canonical(email)}) ON CONFLICT DO NOTHING".update.run(): Unit

  private def insertKid(familyId: UUID, name: String, birthDate: Option[LocalDate])(using DbCon): UUID =
    val id = UUID.randomUUID()
    sql"INSERT INTO children (id, family_id, name, birth_date) VALUES ($id, $familyId, $name, $birthDate)".update.run()
    id

  def join(familyId: UUID, email: String): Task[Unit] = db.connect("join")(addMember(familyId, email))

  def rename(familyId: UUID, name: String): Task[Unit] =
    db.connect("rename")(sql"UPDATE families SET name = $name WHERE id = $familyId".update.run()).unit

  def addKid(familyId: UUID, name: String, birthDate: Option[LocalDate]): Task[UUID] = db.connect("add-kid")(insertKid(familyId, name, birthDate))

  /** False when there's no such kid in this family. */
  def updateKid(familyId: UUID, kidId: UUID, name: String, birthDate: Option[LocalDate]): Task[Boolean] =
    db.connect("update-kid") {
      sql"UPDATE children SET name = $name, birth_date = $birthDate WHERE id = $kidId AND family_id = $familyId".update.run() == 1
    }

  def removeKid(familyId: UUID, kidId: UUID): Task[Unit] =
    db.connect("remove-kid")(sql"DELETE FROM children WHERE id = $kidId AND family_id = $familyId".update.run()).unit

  def members(familyId: UUID): Task[List[Member]] =
    db.connect("members")(sql"SELECT email, joined_at FROM members WHERE family_id = $familyId ORDER BY joined_at".query[Member].run().toList)

  /** Removes a member, unless they're the last one: a family always has someone who can manage it. */
  def removeMember(familyId: UUID, email: String): Task[Boolean] =
    db.transact("remove-member") {
      // Lock the family's member rows, so two people can't remove each other at once.
      val count = sql"SELECT email FROM members WHERE family_id = $familyId FOR UPDATE".query[String].run().size
      count > 1 && sql"DELETE FROM members WHERE family_id = $familyId AND email = ${Emails.canonical(email)}".update.run() == 1
    }

  // ---- Invite links ----

  def createInvite(kind: String, familyId: UUID, by: String): Task[Invite] =
    db.connect("create-invite") {
      val token   = newToken()
      val expires = Instant.now().plusSeconds(InviteDays * 24 * 3600L)
      sql"""INSERT INTO invites (token, kind, family_id, created_by, expires_at)
            VALUES ($token, $kind, $familyId, ${Emails.canonical(by)}, $expires)""".update.run()
      token
    }.flatMap(token => invite(token).someOrFail(IllegalStateException("invite vanished")))

  def invite(token: String): Task[Option[Invite]] =
    db.connect("invite") {
      sql"SELECT $InviteColumns FROM invites i JOIN families f ON f.id = i.family_id WHERE i.token = $token".query[Invite].run().headOption
    }

  /** Unused, unexpired invites a family has sent. */
  def pendingInvites(familyId: UUID): Task[List[Invite]] =
    db.connect("pending-invites") {
      sql"""SELECT $InviteColumns FROM invites i JOIN families f ON f.id = i.family_id
            WHERE i.family_id = $familyId AND i.used_at IS NULL AND i.expires_at > now() ORDER BY i.created_at DESC"""
        .query[Invite].run().toList
    }

  def cancelInvite(familyId: UUID, token: String): Task[Unit] =
    db.connect("cancel-invite")(sql"DELETE FROM invites WHERE token = $token AND family_id = $familyId AND used_at IS NULL".update.run()).unit

  /** Uses an invite, once: the action it allows runs in the same transaction, so a link can't be
    * spent twice by two people tapping at the same moment. None when it's used, expired or gone.
    */
  private def useInvite[A](token: String, email: String, kind: String)(action: DbCon ?=> Invite => A): Task[Option[A]] =
    db.transact("use-invite") {
      sql"""UPDATE invites i SET used_by = ${Emails.canonical(email)}, used_at = now()
            FROM families f WHERE f.id = i.family_id AND i.token = $token AND i.kind = $kind AND i.used_at IS NULL AND i.expires_at > now()
            RETURNING $InviteColumns""".returning[Invite].run().headOption.map(action)
    }

  def acceptJoin(token: String, email: String): Task[Option[UUID]] =
    useInvite(token, email, "join") { i => addMember(i.familyId, email); i.familyId }

  def acceptNewFamily(token: String, email: String, name: String, kids: List[(String, Option[LocalDate])]): Task[Option[UUID]] =
    useInvite(token, email, "new_family")(_ => newFamily(name, kids, email))

  /** `into` starts seeing the inviting family's sayings. */
  def acceptShare(token: String, email: String, into: UUID): Task[Option[UUID]] =
    useInvite(token, email, "share") { i =>
      sql"""INSERT INTO shares (from_family, to_family, accepted_by) VALUES (${i.familyId}, $into, ${Emails.canonical(email)})
            ON CONFLICT DO NOTHING""".update.run()
      i.familyId
    }

  // ---- Sharing ----

  /** Families that let `familyId` see their sayings. */
  def seeing(familyId: UUID): Task[List[FamilyRef]] =
    db.connect("seeing") {
      sql"SELECT f.id, f.name FROM shares s JOIN families f ON f.id = s.from_family WHERE s.to_family = $familyId ORDER BY f.name"
        .query[FamilyRef].run().toList
    }

  /** Families `familyId` shares its sayings with. */
  def sharingWith(familyId: UUID): Task[List[FamilyRef]] =
    db.connect("sharing-with") {
      sql"SELECT f.id, f.name FROM shares s JOIN families f ON f.id = s.to_family WHERE s.from_family = $familyId ORDER BY f.name"
        .query[FamilyRef].run().toList
    }

  def canSee(familyId: UUID, other: UUID): Task[Boolean] =
    db.connect("can-see")(sql"SELECT 1 FROM shares WHERE from_family = $other AND to_family = $familyId".query[Int].run().nonEmpty)

  def stopShare(from: UUID, to: UUID): Task[Unit] =
    db.connect("stop-share")(sql"DELETE FROM shares WHERE from_family = $from AND to_family = $to".update.run()).unit

  // ---- Moving in the sayings from before families ----

  /** Puts entries from before families into the founding family, made if needed, with its first
    * kid from settings; everyone who wrote one becomes a member. Safe to run every start.
    */
  def adoptOrphans(familyName: String, kid: Option[(String, Option[LocalDate])]): Task[Option[(Int, Int)]] =
    db.transact("adopt") {
      if sql"SELECT count(*) FROM entries WHERE family_id IS NULL".query[Long].run().head == 0 then None
      else
        val family = foundingFamily.getOrElse {
          val id = UUID.randomUUID()
          sql"INSERT INTO families (id, name, created_by, founding) VALUES ($id, $familyName, 'migration', true)".update.run()
          id
        }
        val kids  = kidsOf(List(family)).getOrElse(family, Nil)
        val kidId = kids.headOption.map(_.id).orElse(kid.map((n, b) => insertKid(family, n, b)))
        val joined = sql"""INSERT INTO members (family_id, email)
                           SELECT DISTINCT $family::uuid, lower(author_email) FROM entries WHERE family_id IS NULL ON CONFLICT DO NOTHING"""
          .update.run()
        Some((sql"UPDATE entries SET family_id = $family, child_id = $kidId WHERE family_id IS NULL".update.run(), joined))
    }

  private def foundingFamily(using DbCon): Option[UUID] =
    sql"SELECT id FROM families WHERE founding".query[UUID].run().headOption

  def founding: Task[Option[UUID]] = db.connect("founding")(foundingFamily)

object FamilyStore:
  val InviteDays = 14

  /** An [[Invite]], from `invites i JOIN families f`. */
  private val InviteColumns = SqlLiteral("i.token, i.kind, i.family_id, f.name, i.created_by, i.expires_at, i.used_at")

  private val random = SecureRandom()

  private def newToken(): String =
    val bytes = new Array[Byte](18)
    random.nextBytes(bytes)
    Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)
