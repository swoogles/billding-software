package com.billding.platform.auth

import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.test.*

import java.time.Instant

/** The sign-in stores over a real database: identities, names and logins, access requests and
  * grants saved and read back, every column, with emails canonical and targets trimmed.
  */
object AuthStoresSpec extends ZIOSpecDefault:
  private val pause = ZIO.sleep(20.millis) // last_seen and requested_at are now(): keep them apart

  def spec = suite("Auth stores")(
    test("identities: logins and names from the latest account, everyone with their methods") {
      ZIO.scoped(TestDatabase.pool("auth").flatMap { ds =>
        val s = IdentityStore.Postgres(ds)
        for
          before   <- s.loginAndName("ana@example.com")
          unknown  <- s.known("ana@example.com")
          _        <- s.record(VerifiedIdentity("Ana@Example.com", "google", "g-1", None, Some("Ana G")))
          _        <- pause
          _        <- s.record(VerifiedIdentity("ana@example.com", "github", "h-1", Some("ana-old"), Some("Ana H")))
          _        <- pause
          // Signing in again without a name keeps the one GitHub gave before.
          _        <- s.record(VerifiedIdentity("ana@example.com", "github", "h-1", Some("ana"), None))
          _        <- pause
          _        <- s.record(VerifiedIdentity("bo@example.com", "google", "g-2", None))
          login    <- s.githubLogin("ANA@example.com")
          name     <- s.name("ana@example.com")
          both     <- s.loginAndName("ana@example.com")
          boBoth   <- s.loginAndName("bo@example.com")
          known    <- s.known("Ana@Example.com")
          people   <- s.people
        yield
          val ana = people.find(_.email == "ana@example.com").get
          assertTrue(
            before == (None, None), !unknown,
            login.contains("ana"), name.contains("Ana H"), both == (Some("ana"), Some("Ana H")), boBoth == (None, None), known,
            people.map(_.email) == List("bo@example.com", "ana@example.com"),
            ana.methods == Set("google", "github"), ana.githubLogin.contains("ana"),
            ana.lastSeen.isBefore(people.head.lastSeen), ana.lastSeen.isAfter(Instant.now().minusSeconds(60)),
            people.head.githubLogin.isEmpty, people.head.methods == Set("google"),
          )
      })
    },
    test("access requests: again moves the time, dismissing removes it") {
      ZIO.scoped(TestDatabase.pool("auth").flatMap { ds =>
        val s = IdentityStore.Postgres(ds)
        for
          _      <- s.requestAccess("Ana@Example.com", "dance")
          _      <- pause
          _      <- s.requestAccess("bo@example.com", "list")
          first  <- s.requests
          _      <- pause
          _      <- s.requestAccess("ana@example.com", "dance")
          again  <- s.requests
          _      <- s.dismissRequest("ANA@example.com", "dance")
          after  <- s.requests
        yield assertTrue(
          first.map(r => (r.email, r.app)) == List("bo@example.com" -> "list", "ana@example.com" -> "dance"),
          again.map(r => (r.email, r.app)) == List("ana@example.com" -> "dance", "bo@example.com" -> "list"),
          again.head.requestedAt.isAfter(first(1).requestedAt),
          after.map(_.email) == List("bo@example.com"),
        )
      })
    },
    test("policies: none until set, then who gets in") {
      ZIO.scoped(TestDatabase.pool("auth").flatMap { ds =>
        val s = GrantStore.Postgres(ds)
        for
          none <- s.policy("list")
          _    <- ZIO.attemptBlocking(scala.util.Using.resource(ds.getConnection)(c =>
                    c.createStatement.execute("INSERT INTO auth.app_policies (app, anyone, groups, set_by) VALUES ('list', false, '{family,friends}', 'admin@example.com')")))
          set  <- s.policy("list")
        yield assertTrue(none.isEmpty, set.contains(Policy(false, Set("family", "friends"))))
      })
    },
    test("grants: canonical emails, trimmed targets, added once, removed") {
      ZIO.scoped(TestDatabase.pool("auth").flatMap { ds =>
        val s = GrantStore.Postgres(ds)
        for
          none    <- s.targetsFor("ana@example.com")
          _       <- s.add("Ana@Example.com", " app:dance ", "Admin@Example.com")
          _       <- s.add("ana@example.com", "app:dance", "someone@example.com")
          _       <- s.add("ana@example.com", "group:family", "admin@example.com")
          _       <- s.add("bo@example.com", "all", "admin@example.com")
          targets <- s.targetsFor("ANA@example.com")
          all     <- s.all
          _       <- s.remove("ana@example.com", " app:dance")
          left    <- s.targetsFor("ana@example.com")
        yield assertTrue(
          none.isEmpty, targets == Set("app:dance", "group:family"),
          all.map(g => (g.email, g.target, g.grantedBy)) == List(
            ("ana@example.com", "app:dance", "admin@example.com"),
            ("ana@example.com", "group:family", "admin@example.com"),
            ("bo@example.com", "all", "admin@example.com"),
          ),
          all.forall(_.grantedAt.isAfter(Instant.now().minusSeconds(60))),
          left == Set("group:family"),
        )
      })
    },
  ) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore) @@ TestAspect.withLiveClock
