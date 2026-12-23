package com.billding.sayings

import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.hosting.FileStore
import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.test.*

import java.nio.file.Files
import java.time.{Instant, LocalDate}
import java.time.temporal.ChronoUnit

/** Families, kids, members, invites, shares, entries and photos saved and read back over a real
  * database: the dates, the empty birthdays and children, the timestamps and the id arrays.
  */
object SayingsStoreSpec extends ZIOSpecDefault:
  private val ana  = "ana@example.com"
  private val bo   = "Bo@Example.com"
  private val born = LocalDate.of(2021, 3, 14)

  def spec = suite("Sayings store")(
    test("families, kids, members, invites and shares keep every column") {
      ZIO.scoped(TestDatabase.pool(SayingsApp.Schema).flatMap { ds =>
        val f = FamilyStore(ds)
        for
          id       <- f.create("Ana's", List("Sam" -> Some(born), "Kit" -> None), ana)
          made     <- f.family(id).someOrFailException
          kitId     = made.kids.find(_.name == "Kit").get.id
          _        <- f.updateKid(id, kitId, "Kit", Some(born.plusYears(2)))
          lee      <- f.addKid(id, "Lee", None)
          _        <- f.rename(id, "The Ana family")
          invite   <- f.createInvite("join", id, ana)
          pending  <- f.pendingInvites(id)
          joined   <- f.acceptJoin(invite.token, bo)
          again    <- f.acceptJoin(invite.token, bo)
          used     <- f.invite(invite.token).someOrFailException
          members  <- f.members(id)
          isBo     <- f.isMember(id, "bo@example.com")
          mine     <- f.familiesOf(bo)
          other    <- f.create("Bo's", Nil, bo)
          share    <- f.createInvite("share", id, ana)
          shared   <- f.acceptShare(share.token, bo, other)
          seeing   <- f.seeing(other)
          sharing  <- f.sharingWith(id)
          canSee   <- f.canSee(other, id)
          fresh    <- f.createInvite("new_family", id, ana)
          newFam   <- f.acceptNewFamily(fresh.token, "cy@example.com", "Cy's", List("Dot" -> Some(born)))
          cys      <- f.family(newFam.get).someOrFailException
          lastOut  <- f.removeMember(newFam.get, "cy@example.com")
          boOut    <- f.removeMember(id, bo)
          _        <- f.removeKid(id, lee)
          after    <- f.family(id).someOrFailException
        yield assertTrue(
          made.name == "Ana's", !made.founding,
          // Birthdays first, by date; no birthday last.
          made.kids.map(k => (k.name, k.birthDate)) == List("Sam" -> Some(born), "Kit" -> None),
          invite.kind == "join", invite.familyName == "The Ana family", invite.createdBy == ana, invite.usedAt.isEmpty,
          invite.expiresAt.isAfter(Instant.now().plus(13, ChronoUnit.DAYS)),
          pending.map(_.token) == List(invite.token),
          joined.contains(id), again.isEmpty, used.usedAt.nonEmpty,
          members.map(_.email) == List(ana, "bo@example.com"), members.forall(_.joinedAt.isBefore(Instant.now().plusSeconds(1))),
          isBo, mine.map(_.id) == List(id),
          shared.contains(id), seeing.map(r => (r.id, r.name)) == List(id -> "The Ana family"), sharing.map(_.id) == List(other), canSee,
          cys.name == "Cy's", cys.kids.map(k => (k.name, k.birthDate)) == List("Dot" -> Some(born)),
          !lastOut, boOut,
          after.kids.map(k => (k.name, k.birthDate)) == List("Sam" -> Some(born), "Kit" -> Some(born.plusYears(2))),
        )
      })
    },
    test("entries keep their family, child, author and time, with their photos") {
      ZIO.scoped(TestDatabase.pool(SayingsApp.Schema).flatMap { ds =>
        val f  = FamilyStore(ds)
        val at = Instant.parse("2025-06-01T08:30:15.123456Z")
        for
          dir     <- ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("sayings-spec")))(d =>
                       ZIO.attemptBlocking(Files.walk(d).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))).orDie)
          s        = SayingsStore(ds, FileStore.folder(dir))
          family  <- f.create("Ana's", List("Sam" -> None), ana)
          sam     <- f.family(family).map(_.get.kids.head.id)
          first   <- s.add(family, Some(sam), "Clouds!", ana, "Ana", at, List(NewPhoto("image/png", Array[Byte](1, 2, 3))))
          second  <- s.add(family, None, "No one said it", ana, "Ana", at.plusSeconds(60), Nil)
          _       <- s.addPhotos(second, List(NewPhoto("image/jpeg", Array[Byte](4))))
          all     <- s.all(family)
          found   <- s.find(first).someOrFailException
          count   <- s.count(family)
          other   <- s.random(List(family), Some(first))
          photo   <- s.photo(found.photos.head.id)
          _       <- s.delete(first)
          left    <- s.all(family)
        yield assertTrue(
          all.map(_.id) == List(second, first),
          found.familyId == family, found.childId.contains(sam), found.text == "Clouds!", found.authorEmail == ana,
          found.authorName == "Ana", found.createdAt == at, found.photos.map(_.contentType) == List("image/png"),
          all.head.childId.isEmpty, all.head.photos.map(_.contentType) == List("image/jpeg"),
          count == 2, other.map(_.id).contains(second),
          photo.map(p => (p._1, p._2.toList, p._3)).contains(("image/png", List[Byte](1, 2, 3), family)),
          left.map(_.id) == List(second),
        )
      })
    },
    test("sayings from before families move into the founding family, once") {
      ZIO.scoped(TestDatabase.pool(SayingsApp.Schema).flatMap { ds =>
        val f = FamilyStore(ds)
        for
          _       <- Sql(ds, "sayings").connect("orphans") {
                       sql"""INSERT INTO entries (id, text, author_email, author_name)
                             VALUES (gen_random_uuid(), 'Moo', 'Ana@example.com', 'Ana'), (gen_random_uuid(), 'Baa', 'bo@example.com', 'Bo')"""
                         .update.run()
                     }
          adopted <- f.adoptOrphans("Founders", Some("Sam" -> Some(born)))
          again   <- f.adoptOrphans("Founders", None)
          id      <- f.founding.someOrFailException
          family  <- f.family(id).someOrFailException
          members <- f.members(id)
          entries <- SayingsStore(ds, FileStore.folder(java.nio.file.Path.of("."))).all(id)
        yield assertTrue(
          adopted.contains((2, 2)), again.isEmpty, family.founding, family.name == "Founders",
          family.kids.map(k => (k.name, k.birthDate)) == List("Sam" -> Some(born)),
          members.map(_.email).sorted == List("ana@example.com", "bo@example.com"),
          entries.map(_.childId) == List(Some(family.kids.head.id), Some(family.kids.head.id)),
        )
      })
    },
  ) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore) @@ TestAspect.withLiveClock
