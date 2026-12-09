package com.billding.sayings

import zio.*

import java.security.SecureRandom
import java.sql.{Connection, Date, ResultSet, Timestamp}
import java.time.{Instant, LocalDate}
import java.util.{Base64, UUID}
import javax.sql.DataSource

final case class Kid(id: UUID, name: String, birthDate: Option[LocalDate])
final case class Family(id: UUID, name: String, founding: Boolean, kids: List[Kid])
final case class Member(email: String, joinedAt: Instant)
final case class Invite(token: String, kind: String, familyId: UUID, familyName: String, createdBy: String, expiresAt: Instant, usedAt: Option[Instant])
final case class FamilyRef(id: UUID, name: String)

/** Families, their kids and members, invite links, and sharing between families. */
final class FamilyStore(ds: DataSource):
  import FamilyStore.*

  private def withConnection[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause => ZIO.logErrorCause("Sayings family query failed", cause) @@ ZIOAspect.annotated("stage", s"sayings-$stage"))

  private def transaction[A](stage: String)(f: Connection => A): Task[A] =
    withConnection(stage) { c =>
      c.setAutoCommit(false)
      try
        val a = f(c)
        c.commit()
        a
      catch
        case e: Throwable =>
          c.rollback()
          throw e
    }

  private def rows[A](rs: ResultSet)(f: ResultSet => A): List[A] =
    val b = List.newBuilder[A]
    while rs.next() do b += f(rs)
    b.result()

  private def kidsOf(c: Connection, familyIds: List[UUID]): Map[UUID, List[Kid]] =
    if familyIds.isEmpty then Map.empty
    else
      val q = c.prepareStatement("SELECT family_id, id, name, birth_date FROM children WHERE family_id = ANY (?) ORDER BY birth_date NULLS LAST, created_at")
      q.setArray(1, c.createArrayOf("uuid", familyIds.toArray[AnyRef]))
      rows(q.executeQuery())(rs => rs.getObject(1, classOf[UUID]) -> Kid(rs.getObject(2, classOf[UUID]), rs.getString(3), Option(rs.getDate(4)).map(_.toLocalDate)))
        .groupMap(_._1)(_._2)

  /** The families `email` belongs to, oldest membership first. */
  def familiesOf(email: String): Task[List[Family]] =
    withConnection("families") { c =>
      val q = c.prepareStatement(
        "SELECT f.id, f.name, f.founding FROM families f JOIN members m ON m.family_id = f.id WHERE m.email = ? ORDER BY m.joined_at, f.name"
      )
      q.setString(1, com.billding.platform.hosting.Emails.canonical(email))
      val fams = rows(q.executeQuery())(rs => (rs.getObject(1, classOf[UUID]), rs.getString(2), rs.getBoolean(3)))
      val kids = kidsOf(c, fams.map(_._1))
      fams.map((id, name, founding) => Family(id, name, founding, kids.getOrElse(id, Nil)))
    }

  def family(id: UUID): Task[Option[Family]] =
    withConnection("family") { c =>
      val q = c.prepareStatement("SELECT id, name, founding FROM families WHERE id = ?")
      q.setObject(1, id)
      rows(q.executeQuery())(rs => (rs.getObject(1, classOf[UUID]), rs.getString(2), rs.getBoolean(3))).headOption
        .map((id, name, founding) => Family(id, name, founding, kidsOf(c, List(id)).getOrElse(id, Nil)))
    }

  def isMember(familyId: UUID, email: String): Task[Boolean] =
    withConnection("is-member") { c =>
      val q = c.prepareStatement("SELECT 1 FROM members WHERE family_id = ? AND email = ?")
      q.setObject(1, familyId); q.setString(2, com.billding.platform.hosting.Emails.canonical(email))
      q.executeQuery().next()
    }

  def create(name: String, kids: List[(String, Option[LocalDate])], by: String): Task[UUID] =
    transaction("create-family") { c =>
      val id = UUID.randomUUID()
      val f  = c.prepareStatement("INSERT INTO families (id, name, created_by) VALUES (?, ?, ?)")
      f.setObject(1, id); f.setString(2, name); f.setString(3, com.billding.platform.hosting.Emails.canonical(by)); f.executeUpdate()
      addMember(c, id, by)
      kids.foreach((n, b) => insertKid(c, id, n, b))
      id
    }

  private def addMember(c: Connection, familyId: UUID, email: String): Unit =
    val m = c.prepareStatement("INSERT INTO members (family_id, email) VALUES (?, ?) ON CONFLICT DO NOTHING")
    m.setObject(1, familyId); m.setString(2, com.billding.platform.hosting.Emails.canonical(email)); m.executeUpdate()

  private def insertKid(c: Connection, familyId: UUID, name: String, birthDate: Option[LocalDate]): UUID =
    val id = UUID.randomUUID()
    val k  = c.prepareStatement("INSERT INTO children (id, family_id, name, birth_date) VALUES (?, ?, ?, ?)")
    k.setObject(1, id); k.setObject(2, familyId); k.setString(3, name); k.setDate(4, birthDate.map(Date.valueOf).orNull)
    k.executeUpdate()
    id

  def join(familyId: UUID, email: String): Task[Unit] = withConnection("join")(addMember(_, familyId, email))

  def rename(familyId: UUID, name: String): Task[Unit] =
    withConnection("rename") { c =>
      val q = c.prepareStatement("UPDATE families SET name = ? WHERE id = ?")
      q.setString(1, name); q.setObject(2, familyId); q.executeUpdate()
    }.unit

  def addKid(familyId: UUID, name: String, birthDate: Option[LocalDate]): Task[UUID] = withConnection("add-kid")(insertKid(_, familyId, name, birthDate))

  /** False when there's no such kid in this family. */
  def updateKid(familyId: UUID, kidId: UUID, name: String, birthDate: Option[LocalDate]): Task[Boolean] =
    withConnection("update-kid") { c =>
      val q = c.prepareStatement("UPDATE children SET name = ?, birth_date = ? WHERE id = ? AND family_id = ?")
      q.setString(1, name); q.setDate(2, birthDate.map(Date.valueOf).orNull); q.setObject(3, kidId); q.setObject(4, familyId)
      q.executeUpdate() == 1
    }

  def removeKid(familyId: UUID, kidId: UUID): Task[Unit] =
    withConnection("remove-kid") { c =>
      val q = c.prepareStatement("DELETE FROM children WHERE id = ? AND family_id = ?")
      q.setObject(1, kidId); q.setObject(2, familyId); q.executeUpdate()
    }.unit

  def members(familyId: UUID): Task[List[Member]] =
    withConnection("members") { c =>
      val q = c.prepareStatement("SELECT email, joined_at FROM members WHERE family_id = ? ORDER BY joined_at")
      q.setObject(1, familyId)
      rows(q.executeQuery())(rs => Member(rs.getString(1), rs.getTimestamp(2).toInstant))
    }

  /** Removes a member, unless they're the last one: a family always has someone who can manage it. */
  def removeMember(familyId: UUID, email: String): Task[Boolean] =
    transaction("remove-member") { c =>
      // Lock the family's member rows, so two people can't remove each other at once.
      val lock = c.prepareStatement("SELECT email FROM members WHERE family_id = ? FOR UPDATE")
      lock.setObject(1, familyId)
      val count = rows(lock.executeQuery())(_.getString(1)).size
      if count <= 1 then false
      else
        val d = c.prepareStatement("DELETE FROM members WHERE family_id = ? AND email = ?")
        d.setObject(1, familyId); d.setString(2, com.billding.platform.hosting.Emails.canonical(email))
        d.executeUpdate() == 1
    }

  // ---- Invite links ----

  def createInvite(kind: String, familyId: UUID, by: String): Task[Invite] =
    withConnection("create-invite") { c =>
      val token   = newToken()
      val expires = Instant.now().plusSeconds(InviteDays * 24 * 3600L)
      val q = c.prepareStatement("INSERT INTO invites (token, kind, family_id, created_by, expires_at) VALUES (?, ?, ?, ?, ?)")
      q.setString(1, token); q.setString(2, kind); q.setObject(3, familyId); q.setString(4, com.billding.platform.hosting.Emails.canonical(by)); q.setTimestamp(5, Timestamp.from(expires))
      q.executeUpdate()
      token
    }.flatMap(token => invite(token).someOrFail(IllegalStateException("invite vanished")))

  def invite(token: String): Task[Option[Invite]] =
    withConnection("invite") { c =>
      val q = c.prepareStatement(
        """SELECT i.token, i.kind, i.family_id, f.name, i.created_by, i.expires_at, i.used_at
          |FROM invites i JOIN families f ON f.id = i.family_id WHERE i.token = ?""".stripMargin
      )
      q.setString(1, token)
      rows(q.executeQuery())(inviteRow).headOption
    }

  private def inviteRow(rs: ResultSet) =
    Invite(rs.getString(1), rs.getString(2), rs.getObject(3, classOf[UUID]), rs.getString(4), rs.getString(5),
      rs.getTimestamp(6).toInstant, Option(rs.getTimestamp(7)).map(_.toInstant))

  /** Unused, unexpired invites a family has sent. */
  def pendingInvites(familyId: UUID): Task[List[Invite]] =
    withConnection("pending-invites") { c =>
      val q = c.prepareStatement(
        """SELECT i.token, i.kind, i.family_id, f.name, i.created_by, i.expires_at, i.used_at
          |FROM invites i JOIN families f ON f.id = i.family_id
          |WHERE i.family_id = ? AND i.used_at IS NULL AND i.expires_at > now() ORDER BY i.created_at DESC""".stripMargin
      )
      q.setObject(1, familyId)
      rows(q.executeQuery())(inviteRow)
    }

  def cancelInvite(familyId: UUID, token: String): Task[Unit] =
    withConnection("cancel-invite") { c =>
      val q = c.prepareStatement("DELETE FROM invites WHERE token = ? AND family_id = ? AND used_at IS NULL")
      q.setString(1, token); q.setObject(2, familyId); q.executeUpdate()
    }.unit

  /** Uses an invite, once: the action it allows runs in the same transaction, so a link can't be
    * spent twice by two people tapping at the same moment. None when it's used, expired or gone.
    */
  def useInvite[A](token: String, email: String, kind: String)(action: (Connection, Invite) => A): Task[Option[A]] =
    transaction("use-invite") { c =>
      val q = c.prepareStatement(
        """UPDATE invites i SET used_by = ?, used_at = now()
          |FROM families f WHERE f.id = i.family_id AND i.token = ? AND i.kind = ? AND i.used_at IS NULL AND i.expires_at > now()
          |RETURNING i.token, i.kind, i.family_id, f.name, i.created_by, i.expires_at, i.used_at""".stripMargin
      )
      q.setString(1, com.billding.platform.hosting.Emails.canonical(email)); q.setString(2, token); q.setString(3, kind)
      rows(q.executeQuery())(inviteRow).headOption.map(action(c, _))
    }

  def acceptJoin(token: String, email: String): Task[Option[UUID]] =
    useInvite(token, email, "join")((c, i) => { addMember(c, i.familyId, email); i.familyId })

  def acceptNewFamily(token: String, email: String, name: String, kids: List[(String, Option[LocalDate])]): Task[Option[UUID]] =
    useInvite(token, email, "new_family") { (c, _) =>
      val id = UUID.randomUUID()
      val f  = c.prepareStatement("INSERT INTO families (id, name, created_by) VALUES (?, ?, ?)")
      f.setObject(1, id); f.setString(2, name); f.setString(3, com.billding.platform.hosting.Emails.canonical(email)); f.executeUpdate()
      addMember(c, id, email)
      kids.foreach((n, b) => insertKid(c, id, n, b))
      id
    }

  /** `into` starts seeing the inviting family's sayings. */
  def acceptShare(token: String, email: String, into: UUID): Task[Option[UUID]] =
    useInvite(token, email, "share") { (c, i) =>
      val s = c.prepareStatement("INSERT INTO shares (from_family, to_family, accepted_by) VALUES (?, ?, ?) ON CONFLICT DO NOTHING")
      s.setObject(1, i.familyId); s.setObject(2, into); s.setString(3, com.billding.platform.hosting.Emails.canonical(email)); s.executeUpdate()
      i.familyId
    }

  // ---- Sharing ----

  /** Families that let `familyId` see their sayings. */
  def seeing(familyId: UUID): Task[List[FamilyRef]] =
    withConnection("seeing") { c =>
      val q = c.prepareStatement("SELECT f.id, f.name FROM shares s JOIN families f ON f.id = s.from_family WHERE s.to_family = ? ORDER BY f.name")
      q.setObject(1, familyId)
      rows(q.executeQuery())(rs => FamilyRef(rs.getObject(1, classOf[UUID]), rs.getString(2)))
    }

  /** Families `familyId` shares its sayings with. */
  def sharingWith(familyId: UUID): Task[List[FamilyRef]] =
    withConnection("sharing-with") { c =>
      val q = c.prepareStatement("SELECT f.id, f.name FROM shares s JOIN families f ON f.id = s.to_family WHERE s.from_family = ? ORDER BY f.name")
      q.setObject(1, familyId)
      rows(q.executeQuery())(rs => FamilyRef(rs.getObject(1, classOf[UUID]), rs.getString(2)))
    }

  def canSee(familyId: UUID, other: UUID): Task[Boolean] =
    withConnection("can-see") { c =>
      val q = c.prepareStatement("SELECT 1 FROM shares WHERE from_family = ? AND to_family = ?")
      q.setObject(1, other); q.setObject(2, familyId)
      q.executeQuery().next()
    }

  def stopShare(from: UUID, to: UUID): Task[Unit] =
    withConnection("stop-share") { c =>
      val q = c.prepareStatement("DELETE FROM shares WHERE from_family = ? AND to_family = ?")
      q.setObject(1, from); q.setObject(2, to); q.executeUpdate()
    }.unit

  // ---- Moving in the sayings from before families ----

  /** Puts entries from before families into the founding family, made if needed, with its first
    * kid from settings; everyone who wrote one becomes a member. Safe to run every start.
    */
  def adoptOrphans(familyName: String, kid: Option[(String, Option[LocalDate])]): Task[Option[(Int, Int)]] =
    transaction("adopt") { c =>
      val orphans = c.createStatement().executeQuery("SELECT count(*) FROM entries WHERE family_id IS NULL")
      orphans.next()
      if orphans.getInt(1) == 0 then None
      else
        val existing = rows(c.createStatement().executeQuery("SELECT id FROM families WHERE founding"))(_.getObject(1, classOf[UUID])).headOption
        val family = existing.getOrElse {
          val id = UUID.randomUUID()
          val f  = c.prepareStatement("INSERT INTO families (id, name, created_by, founding) VALUES (?, ?, 'migration', true)")
          f.setObject(1, id); f.setString(2, familyName); f.executeUpdate()
          id
        }
        val kids = kidsOf(c, List(family)).getOrElse(family, Nil)
        val kidId = kids.headOption.map(_.id).orElse(kid.map((n, b) => insertKid(c, family, n, b)))
        val authors = c.prepareStatement(
          "INSERT INTO members (family_id, email) SELECT DISTINCT ?::uuid, lower(author_email) FROM entries WHERE family_id IS NULL ON CONFLICT DO NOTHING"
        )
        authors.setObject(1, family)
        val joined = authors.executeUpdate()
        val move = c.prepareStatement("UPDATE entries SET family_id = ?, child_id = ? WHERE family_id IS NULL")
        move.setObject(1, family); move.setObject(2, kidId.orNull)
        Some((move.executeUpdate(), joined))
    }

  def founding: Task[Option[UUID]] =
    withConnection("founding")(c => rows(c.createStatement().executeQuery("SELECT id FROM families WHERE founding"))(_.getObject(1, classOf[UUID])).headOption)

object FamilyStore:
  val InviteDays = 14

  private val random = SecureRandom()

  private def newToken(): String =
    val bytes = new Array[Byte](18)
    random.nextBytes(bytes)
    Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)
