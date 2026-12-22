package com.billding.trmnl

import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.test.*

/** A display and the settings saved and read back over a real database: every device column, the
  * JSONB settings, the calendar address and the message photo, and the empty ones.
  */
object TrmnlStoreSpec extends ZIOSpecDefault:
  def spec = suite("TRMNL store")(
    test("a display keeps every column through setup, wakes and a claim") {
      ZIO.scoped(TestDatabase.pool(TrmnlApp.Schema).flatMap { ds =>
        val s = TrmnlStore(ds)
        for
          made    <- s.setup("AA:BB", "og", "1.5.2")
          fresh   <- s.byKey(made.apiKey).someOrFailException
          _       <- s.seen("AA:BB", Report(Some(4.1), Some(-60), Some("1.6.0"), Some(80), Some(true), Some((800, 480))), "glance")
          // A wake that reports less keeps what's known, but charging is always the latest.
          _       <- s.seen("AA:BB", Report(None, None, None), "bus")
          claimed <- s.claim(s" ${made.friendlyId.toLowerCase} ", "ana@example.com")
          again   <- s.setup("AA:BB", "x", "2.0.0")
          all     <- s.devices
          gone    <- s.forget(made.friendlyId)
          none    <- s.byKey(made.apiKey)
        yield
          val d = all.head
          assertTrue(
            fresh == made, made.claimedBy.isEmpty, made.lastSeen.isEmpty, made.batteryVolts.isEmpty, made.charging.isEmpty,
            claimed, again.apiKey == made.apiKey, all.size == 1,
            d.mac == "AA:BB", d.friendlyId == made.friendlyId, d.model == "x", d.firmware == "2.0.0",
            d.claimedBy.contains("ana@example.com"), d.lastSeen.nonEmpty, d.batteryVolts.contains(4.1), d.wifiRssi.contains(-60),
            d.showing.contains("bus"), d.batteryPercent.contains(80), d.charging.isEmpty, d.width.contains(800), d.height.contains(480),
            gone, none.isEmpty,
          )
      })
    },
    test("settings, the calendar address and the message photo") {
      ZIO.scoped(TestDatabase.pool(TrmnlApp.Schema).flatMap { ds =>
        val s       = TrmnlStore(ds)
        val lineup  = Lineup(refreshMinutes = 30, playlist = List(Slot("fun"), Slot("glance")))
        val photo   = Array[Byte](1, 2, 3)
        for
          empty    <- s.config
          noCal    <- s.calendarUrl
          noPhoto  <- s.messagePhoto
          _        <- s.saveConfig(lineup, "ana@example.com")
          saved    <- s.config
          _        <- s.saveCalendarUrl(Some("https://example.com/cal.ics"), "ana@example.com")
          cal      <- s.calendarUrl
          _        <- s.saveMessage(lineup.copy(refreshMinutes = 15), Some(photo), "ana@example.com")
          withPic  <- s.messagePhoto
          after    <- s.config
          calAfter <- s.calendarUrl
          _        <- s.saveMessage(lineup, None, "ana@example.com")
          noPic    <- s.messagePhoto
          _        <- s.saveCalendarUrl(None, "ana@example.com")
          calGone  <- s.calendarUrl
        yield assertTrue(
          empty == Lineup(), noCal.isEmpty, noPhoto.isEmpty,
          saved == lineup, cal.contains("https://example.com/cal.ics"),
          withPic.map(_.toList).contains(photo.toList), after.refreshMinutes == 15, calAfter == cal,
          noPic.isEmpty, calGone.isEmpty,
        )
      })
    },
  ) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore) @@ TestAspect.withLiveClock
