package com.billding.school

import zio.test.*

object MenuReaderSpec extends ZIOSpecDefault:
  def spec = suite("MenuReader")(
    test("reads a reply, checking days against the month") {
      val reply =
        """```json
          |{"month": "2026-12", "dailyNote": "Fruit and milk daily.",
          | "days": [
          |  {"day": 1, "items": ["Chicken Enchilada Casserole", "Salad"], "allergens": ["Dairy", "wheat"]},
          |  {"day": 4, "items": ["Pizza"], "vegetarian": true, "allergens": ["dairy"]},
          |  {"day": 5, "items": ["Phantom Saturday"]},
          |  {"day": 21, "noSchool": true, "note": "Winter break"},
          |  {"day": 1, "items": ["Duplicate"]},
          |  {"day": 40, "items": ["Nope"]}
          | ]}
          |```""".stripMargin
      val Right(menu) = MenuReader.parse(reply): @unchecked
      assertTrue(
        menu.month.toString == "2026-12",
        menu.dailyNote.contains("Fruit and milk daily."),
        menu.days.map(_.date) == List("2026-12-01", "2026-12-04", "2026-12-21"),
        menu.days.head.items == List("Chicken Enchilada Casserole", "Salad"),
        menu.days.head.allergens == List("dairy", "wheat"),
        menu.days(1).vegetarian,
        menu.days(2).noSchool && menu.days(2).items.isEmpty && menu.days(2).note.contains("Winter break"),
        menu.warnings.exists(_.contains("weekend")),
        menu.warnings.exists(_.contains("twice")),
        menu.warnings.exists(_.contains("day 40")),
        menu.warnings.exists(_.startsWith("Nothing was read for 2026-12-02")),
      )
    },
    test("refuses replies that aren't a menu") {
      assertTrue(
        MenuReader.parse("no idea").isLeft,
        MenuReader.parse("""{"month": "December", "days": []}""").isLeft,
        MenuReader.parse("""{"month": "2026-12", "days": [{"day": 21, "noSchool": true}]}""").isLeft,
      )
    },
    test("only fetches PDFs from the district's file host") {
      assertTrue(
        MenuReader.checkLink("https://resources.finalsite.net/images/v1/gunnisonschoolsnet/abc/DECCB.pdf").isRight,
        MenuReader.checkLink("http://resources.finalsite.net/x/DECCB.pdf").isLeft,
        MenuReader.checkLink("https://evil.example.com/DECCB.pdf").isLeft,
        MenuReader.checkLink("https://finalsite.net.evil.com/a.pdf").isLeft,
        MenuReader.checkLink("https://resources.finalsite.net/images/menu.html").isLeft,
        MenuReader.checkLink("not a link").isLeft,
      )
    },
  )
