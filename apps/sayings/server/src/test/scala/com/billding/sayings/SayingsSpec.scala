package com.billding.sayings

import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.{AppTool, FileStore, SignedInUser}
import zio.*
import zio.test.*

object SayingsSpec extends ZIOSpecDefault:
  def spec = suite("Sayings")(
    test("agent attribution comes from the authenticated member, independently of the child") {
      ZIO.scoped {
        val bill = "billfrasure@gmail.com"
        for
          ds <- TestDatabase.pool("sayings")
          store = SayingsStore(ds, FileStore.folder(java.nio.file.Path.of(".")))
          families = FamilyStore(ds)
          family <- families.create("Example", List("Sam" -> None), bill)
          routes = Api(store, families, "https://example.org").routes
          ctx = AppTool.Context("https://example.org", req => ZIO.scoped(
            routes.runZIO(SignedInUser.claim(req, bill, None)).flatMap(_.body.asString).mapError(_.getMessage)))
          result <- SayingsTools.all.head.run(ctx, Map("text" -> "Clouds!", "speaker" -> "Sam"))
          entries <- store.all(family)
        yield assertTrue(result.contains("Bill"), entries.size == 1, entries.head.authorEmail == bill,
          entries.head.authorName == "Bill", entries.head.childId.nonEmpty, entries.head.text == "Clouds!",
          Api.nameFrom("bill@billdingsoftware.com") == "Bill", Api.nameFrom("amy@example.org") == "Amy")
      }
    } @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore),
    test("production needs SAYINGS_DIR on the volume; locally it has a default") {
      assertTrue(
        SayingsApp.dataDir(Map.empty, isLocal = false).left.exists(_.startsWith("SAYINGS_DIR is not set")),
        SayingsApp.dataDir(Map.empty, isLocal = true).exists(_.toString.endsWith(".billding/sayings")),
        SayingsApp.dataDir(Map("SAYINGS_DIR" -> "relative"), isLocal = true).isLeft,
        SayingsApp.dataDir(Map("SAYINGS_DIR" -> "/data/sayings"), isLocal = false).exists(_.toString == "/data/sayings"),
      )
    },
    test("the birthday for ages comes from SAYINGS_BIRTHDATE, and is optional") {
      assertTrue(
        SayingsApp.birthDate(Map("SAYINGS_BIRTHDATE" -> "2020-01-31")).contains(java.time.LocalDate.of(2020, 1, 31)),
        SayingsApp.birthDate(Map.empty).isEmpty,
        SayingsApp.birthDate(Map("SAYINGS_BIRTHDATE" -> "Jan 31")).isEmpty,
      )
    },
    test("the founding family's first kid comes from SAYINGS_CHILD_NAME, if set") {
      assertTrue(
        SayingsApp.childName(Map("SAYINGS_CHILD_NAME" -> " Ada ")).contains("Ada"),
        SayingsApp.childName(Map.empty).isEmpty,
      )
    },
    test("Sayings is open to anyone signed in; the family group counts as granted") {
      assertTrue(
        SayingsApp.access == com.billding.platform.hosting.Access.SignedIn,
        SayingsApp.grantGroups == Set("family"),
        SayingsApp.subdomain == "sayings",
        SayingsOldAddress.subdomain == "sayings.family",
      )
    },
    test("a writer's name comes from their email until they pick one") {
      assertTrue(Api.nameFrom("jane.doe@example.com") == "Jane", Api.nameFrom("bill@example.com") == "Bill")
    },
  )
