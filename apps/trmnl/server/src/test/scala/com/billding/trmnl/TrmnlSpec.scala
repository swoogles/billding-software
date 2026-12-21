package com.billding.trmnl

import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.io.ByteArrayInputStream
import java.time.{ZoneId, ZonedDateTime}
import javax.imageio.ImageIO

object TrmnlSpec extends ZIOSpecDefault:
  private val Base = "https://trmnl.example.com"

  private def call(routes: Routes[Any, Response], method: Method, path: String, as: Option[String] = None,
      body: String = "", headers: Map[String, String] = Map.empty): ZIO[Any, Throwable, (Status, Chunk[Byte])] =
    val base = Request(method = method, url = URL.decode(path).toOption.get, body = Body.fromString(body),
      headers = Headers(headers.map((k, v) => Header.Custom(k, v)).toSeq*))
    ZIO.scoped(routes.runZIO(as.fold(base)(SignedInUser.claim(base, _, None))).flatMap(r => r.body.asChunk.map(r.status -> _)))

  private def text(c: Chunk[Byte]) = String(c.toArray, "UTF-8")
  private def field(c: Chunk[Byte], name: String): Option[String] =
    text(c).fromJson[Json].toOption.flatMap(_.asObject).flatMap(_.get(name)).map {
      case Json.Str(s) => s
      case other       => other.toJson
    }
  private def image(bytes: Array[Byte]) = ImageIO.read(ByteArrayInputStream(bytes))

  private val Zone = ZoneId.of("America/Denver")
  private def at(day: Int, hour: Int) = ZonedDateTime.of(2026, 12, day, hour, 0, 0, 0, Zone) // Dec 21, 2026 is a Monday

  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  /** Writes each drawn screen to TRMNL_SNAPSHOTS (a folder) to look at, when it's set. */
  private def snapshot(name: String, bytes: Array[Byte]): UIO[Unit] =
    ZIO.foreachDiscard(sys.env.get("TRMNL_SNAPSHOTS"))(dir =>
      ZIO.attemptBlocking(java.nio.file.Files.write(java.nio.file.Path.of(dir, s"$name.png"), bytes)).orDie)

  private def checkPictureX(name: String, img: java.awt.image.BufferedImage) =
    val bytes = Draw.png(img)
    snapshot(name, bytes).as(assertTrue(img.getWidth == 1872, img.getHeight == 1404, bytes.length < 750_000))

  private def checkPicture(name: String, img: java.awt.image.BufferedImage) =
    val bytes = Draw.png(img)
    snapshot(name, bytes).as(assertTrue(img.getWidth == 800, img.getHeight == 480, bytes.length < 90_000))

  // A small Google-style feed: a weekly class with one week skipped and one moved, a cancelled
  // meeting, a two-day all-day trip, a UTC event, and an event from last month.
  private val Ics =
    """BEGIN:VCALENDAR
      |VERSION:2.0
      |PRODID:-//Google Inc//Google Calendar 70.9054//EN
      |BEGIN:VTIMEZONE
      |TZID:America/Denver
      |BEGIN:STANDARD
      |DTSTART:19701101T020000
      |TZOFFSETFROM:-0600
      |TZOFFSETTO:-0700
      |RRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU
      |END:STANDARD
      |BEGIN:DAYLIGHT
      |DTSTART:19700308T020000
      |TZOFFSETFROM:-0700
      |TZOFFSETTO:-0600
      |RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU
      |END:DAYLIGHT
      |END:VTIMEZONE
      |BEGIN:VEVENT
      |UID:class@example
      |SUMMARY:Piano lesson
      |DTSTART;TZID=America/Denver:20261103T160000
      |DTEND;TZID=America/Denver:20261103T170000
      |RRULE:FREQ=WEEKLY;BYDAY=TU,TH
      |EXDATE;TZID=America/Denver:20261224T160000
      |END:VEVENT
      |BEGIN:VEVENT
      |UID:class@example
      |RECURRENCE-ID;TZID=America/Denver:20261222T160000
      |SUMMARY:Piano lesson (moved)
      |DTSTART;TZID=America/Denver:20261222T180000
      |DTEND;TZID=America/Denver:20261222T190000
      |END:VEVENT
      |BEGIN:VEVENT
      |UID:meeting@example
      |SUMMARY:Cancelled meeting
      |STATUS:CANCELLED
      |DTSTART:20261221T200000Z
      |DTEND:20261221T210000Z
      |END:VEVENT
      |BEGIN:VEVENT
      |UID:trip@example
      |SUMMARY:Ski trip
      |DTSTART;VALUE=DATE:20261226
      |DTEND;VALUE=DATE:20261228
      |END:VEVENT
      |BEGIN:VEVENT
      |UID:call@example
      |SUMMARY:Call Grandma
      |DTSTART:20261221T190000Z
      |DTEND:20261221T193000Z
      |END:VEVENT
      |BEGIN:VEVENT
      |UID:old@example
      |SUMMARY:Last month
      |DTSTART:20261115T190000Z
      |DTEND:20261115T193000Z
      |END:VEVENT
      |END:VCALENDAR
      |""".stripMargin.replace("\n", "\r\n")

  def spec = suite("TRMNL")(
    suite("rotation")(
      test("goes round the screens allowed now, skipping ones out of their hours") {
        val s = Lineup(playlist = List(Slot("glance"), Slot("bus", from = 6, until = 10), Slot("fun")))
        val morning = (0 until 4).scanLeft((Screen.Glance: Screen, -1)) { case ((_, last), _) =>
          val (screen, next, _) = Rotation.pick(s, at(21, 7), last); (screen, next)
        }.drop(1).map(_._1.id)
        val evening = Rotation.pick(s, at(21, 19), 0)._1
        assertTrue(morning == List("glance", "bus", "fun", "glance"), evening == Screen.Fun)
      },
      test("keeps to a screen's days") {
        val s = Lineup(playlist = List(Slot("glance", days = Set(6, 7)), Slot("fun")))
        assertTrue(Rotation.pick(s, at(21, 9), 0)._1 == Screen.Fun, Rotation.pick(s, at(26, 9), 1)._1 == Screen.Glance)
      },
      test("a pin wins; a next-wake pin clears itself; an expired pin is dropped") {
        val s = Lineup(playlist = List(Slot("glance")))
        val once = Rotation.pick(s.copy(pin = Some(Pin("bus", once = true))), at(21, 9), 0)
        val held = Rotation.pick(s.copy(pin = Some(Pin("fun"))), at(21, 9), 0)
        val old  = Rotation.pick(s.copy(pin = Some(Pin("fun", until = Some(at(21, 8).toInstant.toString)))), at(21, 9), 0)
        assertTrue(
          once._1 == Screen.Bus, once._3.exists(_.pin.isEmpty),
          held._1 == Screen.Fun, held._3.isEmpty,
          old._1 == Screen.Glance, old._3.exists(_.pin.isEmpty),
        )
      },
      test("the message screen only takes a turn when there's a message; nothing allowed shows the glance") {
        val s = Lineup(playlist = List(Slot("message"), Slot("bus", from = 6, until = 7)))
        assertTrue(
          Rotation.pick(s, at(21, 9), 0)._1 == Screen.Glance,
          Rotation.pick(s.copy(message = Some(Message("hi"))), at(21, 9), 0)._1 == Screen.Message,
        )
      },
    ),
    suite("the button")(
      test("rewind goes back one; restart starts over; hold pins what's showing, and lets go") {
        val c = Lineup(playlist = List(Slot("glance"), Slot("groceries"), Slot("fun")))
        val t = at(21, 12)
        def after(action: String, last: Int, cfg: Lineup = c, showing: Option[String] = None) =
          val (cfg2, from) = Button.press(action, cfg, last, showing)
          (Rotation.pick(cfg2, t, from)._1.id, cfg2)
        assertTrue(
          after("none", 1)._1 == "fun",                 // last showed groceries (place 1): next is fun
          after("rewind", 1)._1 == "glance",            // back one
          after("rewind", 0)._1 == "fun",               // back from the first wraps round
          after("restart_playlist", 2)._1 == "glance",
          after("toggle_hold", 1, showing = Some("groceries")) == ("groceries", c.copy(pin = Some(Pin("groceries")))),
          after("toggle_hold", 1, cfg = c.copy(pin = Some(Pin("groceries")))) == ("fun", c),
          Button.action("true", c) == "rewind", Button.action("toggle_hold", c) == "toggle_hold",
          Button.action("add_wifi", c.copy(button = "none")) == "none",
          Lineup.check(c.copy(button = "add_wifi")).isLeft, Lineup.check(c.copy(button = "toggle_hold")).isRight,
        )
      },
    ),
    test("what a display reports: battery percent (sent or estimated), charging, size") {
      def from(h: Map[String, String]) = Report.from(h.get)
      val og = from(Map("Battery-Voltage" -> "3.84", "RSSI" -> "-61", "FW-Version" -> "1.8.16", "Width" -> "800", "Height" -> "480", "USB-Connected" -> "false"))
      val x = from(Map("Battery-Voltage" -> "3.90", "Percent-Charged" -> "88", "Battery-Charging" -> "1", "Width" -> "1872", "Height" -> "1404"))
      val odd = from(Map("Battery-Voltage" -> "0.00", "Width" -> "99999", "Height" -> "480"))
      assertTrue(
        og.batteryPercent.contains(50), og.charging.contains(false), og.size.contains((800, 480)), og.firmware.contains("1.8.16"),
        x.batteryPercent.contains(88), x.charging.contains(true), x.size.contains((1872, 1404)),
        odd.batteryVolts.isEmpty, odd.batteryPercent.isEmpty, odd.size.isEmpty,
        Report.percentFromVolts(4.3) == 100, Report.percentFromVolts(3.0) == 0, Report.percentFromVolts(4.05) == 83,
        Firmware.behind("1.8.16", "1.8.22"), Firmware.behind("v1.7.9", "1.8.0"), !Firmware.behind("1.8.22", "1.8.22"),
        !Firmware.behind("1.9.0", "1.8.22"), !Firmware.behind("", "1.8.22"),
        Api.troubling("ESP_RST_PANIC"), !Api.troubling("ESP_RST_DEEPSLEEP"),
      )
    },
    test("settings are checked") {
      assertTrue(
        Lineup.check(Lineup(refreshMinutes = 7)).isLeft,
        Lineup.check(Lineup(playlist = List(Slot("bus", from = 10, until = 9)))).isLeft,
        Lineup.check(Lineup(playlist = List(Slot("glance", days = Set.empty)))).isLeft,
        Lineup.check(Lineup(playlist = List(Slot("nope"), Slot("glance"), Slot("glance")))).map(_.playlist.map(_.screen)) == Right(List("glance")),
      )
    },
    suite("drawing")(
      test("the family glance") {
        checkPicture("glance", Draw.glance(Content.Glance(
          "Monday, December 21",
          Some(Content.Lunch("Today", List("Chicken tenders", "Mashed potatoes", "Green beans", "Apple slices"), false, None)),
          List(Content.Bus("Riverbend", "Eleventh & Virginia", List("7:15 AM" -> 12, "7:45 AM" -> 42)), Content.Bus("Riverbend", "4-way", List("10:59 AM" -> 3, "11:29 AM" -> 33))),
          Content.Dance(Some(("Uprising rehearsal", "Sun Dec 28, 5:30 PM", "Gunnison Arts Center")), Some("Move the Butte", 54L)),
          Some(Content.Groceries(List("Produce" -> List("Bananas", "Yellow onion (2)", "Spinach"), "Dairy" -> List("Milk (1 gal)", "Butter")))),
        )))
      },
      test("the family glance with the calendar") {
        val cal = Agenda.days(Agenda.events(Ics, at(21, 0), at(29, 0)).toOption.get, at(21, 9))
        checkPicture("glance-calendar", Draw.glance(Content.Glance(
          "Monday, December 21",
          Some(Content.Lunch("Today", List("Chicken tenders", "Mashed potatoes", "Green beans", "Apple slices"), false, None)),
          List(Content.Bus("Riverbend", "Eleventh & Virginia", List("7:15 AM" -> 12, "7:45 AM" -> 42)), Content.Bus("Riverbend", "4-way", List("10:59 AM" -> 3, "11:29 AM" -> 33))),
          Content.Dance(Some(("Uprising rehearsal", "Sun Dec 28, 5:30 PM", "Gunnison Arts Center")), Some("Move the Butte", 54L)),
          Some(Content.Groceries(List("Produce" -> List("Bananas", "Yellow onion (2)", "Spinach"), "Dairy" -> List("Milk (1 gal)", "Butter")))),
          Some(cal),
        )))
      },
      test("a busy calendar runs out of room gracefully") {
        val busy = Content.Calendar((0 until 5).toList.map(d => s"Day $d" -> (0 until 4).toList.map(i => s"${i + 8}a" -> s"Something with a fairly long name number $i")))
        checkPicture("glance-calendar-busy", Draw.glance(Content.Glance("Monday, December 21", None, Nil, Content.Dance(None, None), None, Some(busy))))
      },
      test("drawn for a TRMNL X: same layout, scaled up sharp, centred") {
        val img = Draw.sized(Some((1872, 1404)))(Draw.claim("A4PMEN", "trmnl.example.com"))
        checkPictureX("claim-x", img)
      },
      test("the glance with nothing to show") {
        checkPicture("glance-empty", Draw.glance(Content.Glance("Saturday, July 4", None, Nil, Content.Dance(None, None), None)))
      },
      test("groceries, more than fit") {
        val sections = List("Produce", "Dairy", "Bakery", "Pantry", "Frozen", "Household").map(s => s -> (1 to 9).map(i => s"$s item number $i").toList)
        checkPicture("groceries", Draw.groceries(Some(Content.Groceries(sections)), "Monday, December 21"))
      },
      test("the next bus") {
        checkPicture("bus", Draw.bus(List(Content.Bus("Four Way", "Mountaineer Square",
          List("7:15 AM" -> 12, "7:45 AM" -> 42, "8:15 AM" -> 72, "8:45 AM" -> 102, "9:15 AM" -> 132, "9:45 AM" -> 162))), "Monday, December 21"))
      },
      test("the next bus each way") {
        checkPicture("bus-both", Draw.bus(List(
          Content.Bus("Riverbend", "Eleventh & Virginia", List("12:05 PM" -> 7, "1:05 PM" -> 67, "2:05 PM" -> 127, "3:05 PM" -> 187)),
          Content.Bus("Riverbend", "4-way", List("11:14 AM" -> 16, "12:14 PM" -> 76, "1:14 PM" -> 136, "2:14 PM" -> 196)),
        ), "Monday, December 21"))
      },
      test("a saying and a recipe") {
        for
          a <- checkPicture("fun-saying", Draw.fun(Content.Fun.Saying("Daddy, when I grow up I want to be a snowplow so everyone can get to school.", "Bill", "March 2026"), "x"))
          b <- checkPicture("fun-recipe", Draw.fun(Content.Fun.Recipe("Grandma's green chile stew",
                 List("2 lb pork shoulder", "1 yellow onion", "4 cloves garlic", "2 cups roasted green chile", "3 potatoes", "4 cups chicken stock", "1 tsp cumin", "salt")), "x"))
        yield a && b
      },
      test("a message, a dithered photo, and the claim screen") {
        val photo = java.awt.image.BufferedImage(1200, 900, java.awt.image.BufferedImage.TYPE_INT_RGB)
        val g = photo.createGraphics()
        g.setPaint(java.awt.GradientPaint(0, 0, java.awt.Color.BLACK, 1200, 900, java.awt.Color.WHITE)); g.fillRect(0, 0, 1200, 900); g.dispose()
        val dithered = Draw.png(Draw.dither(photo))
        for
          a <- checkPicture("message", Draw.message("Happy birthday, Ana! Cake at 6.", None, "x"))
          b <- checkPicture("message-photo", Draw.message("Snow day!", Some(dithered), "x"))
          c <- checkPicture("claim", Draw.claim("K7PX2Q", "trmnl.billdingsoftware.com"))
        yield a && b && c
      },
    ),
    suite("calendar")(
      test("reads a feed: repeats, a skipped week, a moved occurrence, cancellations, all-day spans") {
        val from = at(21, 0)
        val events = Agenda.events(Ics, from, from.plusDays(10)).toOption.get
        def on(title: String) = events.filter(_.title == title).map(e => e.start.toLocalDate.getDayOfMonth -> e.start.getHour)
        assertTrue(
          on("Piano lesson") == List(29 -> 16), // Tue 22 moved, Thu 24 skipped, then Tue 29 (window ends as the 31st starts)
          on("Piano lesson (moved)") == List(22 -> 18),
          on("Cancelled meeting").isEmpty,
          on("Last month").isEmpty,
          on("Call Grandma") == List(21 -> 12), // 19:00 UTC is noon in Denver
          events.exists(e => e.title == "Ski trip" && e.allDay),
        )
      },
      test("groups the week for the screen, dropping what's over") {
        val now = at(21, 13) // after the noon call
        val cal = Agenda.days(Agenda.events(Ics, at(21, 0), at(29, 0)).toOption.get, now)
        assertTrue(
          cal.days.map(_._1) == List("Tomorrow", "Saturday, Dec 26", "Sunday, Dec 27"),
          cal.days.head._2 == List("6p" -> "Piano lesson (moved)"),
          cal.days(1)._2 == List("All day" -> "Ski trip"), cal.days(2)._2 == List("All day" -> "Ski trip"),
        )
      },
      test("a feed that isn't iCal is refused, and only https (or webcal) addresses are taken") {
        assertTrue(
          Agenda.events("<html>nope</html>", at(21, 0), at(22, 0)).isLeft,
          Agenda.normalize("webcal://calendar.google.com/x/basic.ics") == Right("https://calendar.google.com/x/basic.ics"),
          Agenda.normalize("http://calendar.google.com/x/basic.ics").isLeft,
          Agenda.normalize("not a url").isLeft,
          Api.calendarHint("https://calendar.google.com/calendar/ical/someone%40gmail.com/private-abc/basic.ics") == "calendar.google.com",
        )
      },
    ),
    test("the bus screen reads cb-bus's timetable") {
      val s = Screens(null, Base)
      val both = s.bus(Lineup(), at(21, 7)) // Riverbend, south to Eleventh & Virginia and north to 4-way
      val one = s.bus(Lineup(busAlsoTo = ""), at(21, 7))
      assertTrue(
        both.map(_.to) == List("Eleventh & Virginia", "4-way"), both.forall(_.from == "Riverbend"),
        both.forall(b => b.trips.nonEmpty && b.trips.head._2 >= 0),
        one.map(_.to) == List("Eleventh & Virginia"),
        s.clock(0) == "12:00 AM", s.clock(13 * 60 + 5) == "1:05 PM",
      )
    },
    test("a display sets up, shows its claim code, is claimed, then shows screens") {
      ZIO.scoped(TestDatabase.pool(TrmnlApp.Schema).flatMap(TrmnlApp.build(_, Base)).flatMap { r =>
        val mac = s"AA:BB:CC:${scala.util.Random.nextInt(99999)}"
        for
          setup   <- call(r, Method.GET, "/api/setup", headers = Map("ID" -> mac, "Model" -> "og", "FW-Version" -> "1.5.2"))
          key      = field(setup._2, "api_key").get
          code     = field(setup._2, "friendly_id").get
          again   <- call(r, Method.GET, "/api/setup", headers = Map("ID" -> mac))
          before  <- call(r, Method.GET, "/api/display", headers = Map("ID" -> mac, "Access-Token" -> key, "Battery-Voltage" -> "4.1", "RSSI" -> "-60"))
          seen1   <- call(r, Method.GET, "/api/state", Some("ana@example.com"))
          wrong   <- call(r, Method.POST, "/api/devices/ZZZZZZ/claim", Some("ana@example.com"))
          claimed <- call(r, Method.POST, s"/api/devices/$code/claim", Some("ana@example.com"))
          _       <- call(r, Method.POST, "/api/show", Some("ana@example.com"), ShowNow("bus", "once").toJson)
          after   <- call(r, Method.GET, "/api/display", headers = Map("ID" -> mac, "Access-Token" -> key))
          next    <- call(r, Method.GET, "/api/display", headers = Map("ID" -> mac, "Access-Token" -> key))
          // A TRMNL X wake, then a double-press to hold the screen, then another to let go.
          xWake    = Map("ID" -> mac, "Access-Token" -> key, "Width" -> "1872", "Height" -> "1404", "Percent-Charged" -> "73.0", "Battery-Charging" -> "1")
          held    <- call(r, Method.GET, "/api/display", headers = xWake + ("special_function" -> "toggle_hold"))
          heldPic <- call(r, Method.GET, field(held._2, "image_url").get.stripPrefix(Base))
          holding <- call(r, Method.GET, "/api/state", Some("ana@example.com"))
          _       <- call(r, Method.GET, "/api/display", headers = xWake + ("special_function" -> "toggle_hold"))
          url      = field(after._2, "image_url").get
          picture <- call(r, Method.GET, url.stripPrefix(Base))
          state   <- call(r, Method.GET, "/api/state", Some("ana@example.com"))
          stranger <- call(r, Method.GET, "/api/display", headers = Map("Access-Token" -> "nope"))
          _       <- call(r, Method.DELETE, s"/api/devices/$code", Some("ana@example.com"))
        yield
          val st = text(state._2).fromJson[State].toOption.get
          val dev = st.devices.find(_.friendlyId == code).get
          assertTrue(
            setup._1 == Status.Ok, key.length == 32, code.length == 6,
            field(again._2, "api_key").contains(key),
            field(before._2, "status").contains("0"),
            text(seen1._2).fromJson[State].toOption.get.devices.find(_.friendlyId == code).exists(d => !d.claimed && d.showing.contains("claim")),
            wrong._1 == Status.NotFound, claimed._1 == Status.Ok,
            field(after._2, "refresh_rate").contains("900"),
            field(after._2, "special_function").contains("rewind"),
            image(heldPic._2.toArray).getWidth == 1872, image(heldPic._2.toArray).getHeight == 1404,
            text(holding._2).fromJson[State].toOption.get.config.pin.exists(p => p.until.isEmpty && !p.once &&
              text(next._2).nonEmpty && Screen.find(p.screen).isDefined),
            dev.batteryPercent.contains(73), dev.charging.contains(true), dev.width.contains(1872),
            dev.claimed, dev.batteryVolts.contains(4.1), dev.wifiRssi.contains(-60),
            st.config.pin.isEmpty, // the next-wake pin was used up
            picture._1 == Status.Ok, image(picture._2.toArray).getWidth == 800,
            field(stranger._2, "status").contains("500"),
          )
      })
    } @@ withDb @@ TestAspect.withLiveClock,
    test("settings, show now and messages from the page") {
      ZIO.scoped(TestDatabase.pool(TrmnlApp.Schema).flatMap(TrmnlApp.build(_, Base)).flatMap { r =>
        val as = Some("ana@example.com")
        for
          bad     <- call(r, Method.PUT, "/api/config", as, Lineup(busFrom = "Nowhere").toJson)
          badAlso <- call(r, Method.PUT, "/api/config", as, Lineup(busAlsoTo = "Nowhere").toJson)
          good    <- call(r, Method.PUT, "/api/config", as, Lineup(refreshMinutes = 30, playlist = List(Slot("fun"), Slot("glance"))).toJson)
          hour    <- call(r, Method.POST, "/api/show", as, ShowNow("groceries", "hour").toJson)
          cleared <- call(r, Method.DELETE, "/api/show", as)
          empty   <- call(r, Method.POST, "/api/message", as, NewMessage("  ").toJson)
          photo    = { val o = java.io.ByteArrayOutputStream(); ImageIO.write(java.awt.image.BufferedImage(300, 200, java.awt.image.BufferedImage.TYPE_INT_RGB), "png", o); java.util.Base64.getEncoder.encodeToString(o.toByteArray) }
          sent    <- call(r, Method.POST, "/api/message", as, NewMessage("Snow day!", s"data:image/png;base64,$photo").toJson)
          preview <- call(r, Method.GET, "/api/preview/message.png", as)
          gone    <- call(r, Method.DELETE, "/api/message", as)
          glance  <- call(r, Method.GET, "/api/preview/glance.png", as)
          badCal  <- call(r, Method.PUT, "/api/calendar", as, CalendarLink("http://example.com/cal.ics").toJson)
          noCal   <- call(r, Method.DELETE, "/api/calendar", as)
          nobody  <- call(r, Method.PUT, "/api/config", None, Lineup().toJson)
        yield
          def settings(c: Chunk[Byte]) = text(c).fromJson[Lineup].toOption.get
          assertTrue(
            bad._1 == Status.BadRequest, badAlso._1 == Status.BadRequest,
            good._1 == Status.Ok, settings(good._2).refreshMinutes == 30,
            settings(hour._2).pin.exists(p => p.screen == "groceries" && p.until.isDefined),
            settings(cleared._2).pin.isEmpty,
            empty._1 == Status.BadRequest,
            settings(sent._2).message.exists(m => m.photo && m.text == "Snow day!"), settings(sent._2).pin.exists(_.screen == "message"),
            preview._1 == Status.Ok, image(preview._2.toArray).getHeight == 480,
            settings(gone._2).message.isEmpty, settings(gone._2).pin.isEmpty,
            glance._1 == Status.Ok,
            badCal._1 == Status.BadRequest,
            noCal._1 == Status.Ok, field(noCal._2, "calendar").isEmpty,
            nobody._1 == Status.Unauthorized,
          )
      })
    } @@ withDb @@ TestAspect.withLiveClock,
  ) @@ TestAspect.sequential @@ TestAspect.timeout(60.seconds)
