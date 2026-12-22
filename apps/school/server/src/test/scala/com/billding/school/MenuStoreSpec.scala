package com.billding.school

import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.test.*

import java.time.{Instant, LocalDate, YearMonth}

/** A month's menu saved and read back over a real database: the dates, the text arrays (empty
  * ones too), the empty notes, the PDF, and a second reading replacing the first.
  */
object MenuStoreSpec extends ZIOSpecDefault:
  private val dec = ReadMenu(YearMonth.of(2026, 12), Some("Milk with every lunch"), List(
    LunchDay("2026-12-07", items = List("Pizza", "Salad"), vegetarian = true, allergens = List("milk", "wheat"), note = Some("Pizza day")),
    LunchDay("2026-12-08", items = List("Tacos")),
    LunchDay("2026-12-24", noSchool = true),
  ), Nil)

  def spec = suite("Menu store")(
    test("every column of a month and its days, and a new reading replaces the old") {
      ZIO.scoped(TestDatabase.pool("school").flatMap { ds =>
        val s = MenuStore(ds)
        for
          _          <- s.save(dec, "https://example.com/dec.pdf", Array[Byte](1, 2), "ana@example.com")
          (days, ms) <- s.lunch(LocalDate.of(2026, 12, 8))
          all        <- s.lunch(LocalDate.of(2026, 12, 1)).map(_._1)
          pdf        <- s.pdf(YearMonth.of(2026, 12))
          none       <- s.pdf(YearMonth.of(2026, 11))
          _          <- s.save(dec.copy(dailyNote = None, days = dec.days.take(1)), "https://example.com/dec2.pdf", Array[Byte](3), "bo@example.com")
          (again, ms2) <- s.lunch(LocalDate.of(2026, 12, 1))
          // A day after every menu still gets the latest month, for the banner.
          (later, ms3) <- s.lunch(LocalDate.of(2027, 3, 1))
        yield assertTrue(
          all == dec.days, days == dec.days.drop(1),
          ms.map(m => (m.month, m.sourceUrl, m.dailyNote)) == List(("2026-12", "https://example.com/dec.pdf", Some("Milk with every lunch"))),
          Instant.parse(ms.head.readAt).isAfter(Instant.now().minusSeconds(60)),
          pdf.map(_.toList).contains(List[Byte](1, 2)), none.isEmpty,
          again == dec.days.take(1), ms2.map(m => (m.sourceUrl, m.dailyNote)) == List(("https://example.com/dec2.pdf", None)),
          later.isEmpty, ms3.map(_.month) == List("2026-12"),
        )
      })
    },
  ) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore) @@ TestAspect.withLiveClock
