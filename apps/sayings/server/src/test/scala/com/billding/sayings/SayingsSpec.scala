package com.billding.sayings

import zio.test.*

object SayingsSpec extends ZIOSpecDefault:
  def spec = suite("Sayings")(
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
    test("the title names her only when SAYINGS_CHILD_NAME is set") {
      assertTrue(
        SayingsApp.titleFor(SayingsApp.childName(Map("SAYINGS_CHILD_NAME" -> "Ada"))) == "Ada's sayings",
        SayingsApp.titleFor(SayingsApp.childName(Map.empty)) == "Sayings",
      )
    },
    test("a writer's name comes from their email until they pick one") {
      assertTrue(Api.nameFrom("jane.doe@example.com") == "Jane", Api.nameFrom("bill@example.com") == "Bill")
    },
    test("imported photos get their type from the file name") {
      assertTrue(Importer.contentTypeOf("IMG_1.JPG") == "image/jpeg", Importer.contentTypeOf("a.png") == "image/png")
    },
  )
