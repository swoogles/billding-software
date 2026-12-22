package com.billding.dance

import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

object GoogleCalendarSpec extends ZIOSpecDefault:
  import GoogleCalendar.*
  private val config = Config("test-client", "test-secret", "https://dance.example.org")
  private val path = GoogleSubscriptions.Prefix

  /** Emulates Google's API only. The OAuth handlers and publisher database are real. */
  private class Fake extends Transport:
    var log = List.empty[(String, String, String)]
    var scope = Publisher
    var member = false
    var hidden = false
    var calendarCount = 0
    var posts = Map.empty[String, List[String]]
    var listing = """{"items":[]}"""
    var denied = false

    def send(method: String, url: String, token: String, body: String): Task[(Int, String)] = ZIO.attempt {
      log = log :+ (method, url, body)
      if url == TokenUrl then
        val refresh = if scope == Publisher then ""","refresh_token":"test-refresh"""" else ""
        200 -> s"""{"access_token":"test-access","scope":"$scope"$refresh}"""
      else if token != "test-access" || denied then 403 -> "denied"
      else if url == Base + "/calendars" then
        calendarCount += 1
        200 -> s"""{"id":"dance$calendarCount@group.calendar.google.com"}"""
      else if url.endsWith("/acl/default") then 404 -> ""
      else if url.contains("/acl?") then 200 -> """{"role":"reader"}"""
      else if url.contains("/users/me/calendarList") then
        if method == "GET" && !member then 404 -> ""
        else
          member = true
          if method != "GET" then hidden = false
          200 -> s"""{"selected":true,"hidden":$hidden}"""
      else if url.contains("/events?") then 200 -> listing
      else if url.endsWith("/events") && method == "POST" then
        posts = posts.updated(url, body :: posts.getOrElse(url, Nil))
        200 -> "{}"
      else if url.contains("/events/") then 200 -> "{}"
      else throw new Exception("Unexpected request")
    }

  private def begin(action: String) = Request(method = Method.POST, url = URL.decode(s"$path/$action").toOption.get)
    .addHeader(Header.Custom("Origin", config.origin))

  private def admin(r: Request) = SignedInUser.claim(r, "owner@example.org", None, admin = true)

  private def callback(start: Response, code: String = "test"): Request =
    val location = URL.decode(start.headers.get("Location").get).toOption.get
    val state = Request.get(location).queryParam("state").get
    val cookie = start.headers.getAll(Header.SetCookie).head.value
    Request.get(URL.decode(s"$path/callback?state=$state&code=$code").toOption.get)
      .addHeader(Header.Cookie(NonEmptyChunk(Cookie.Request(cookie.name, cookie.content))))

  def spec = suite("Dance Google Calendar")(
    test("subscribe once, reveal hidden membership, and respect a refusal") {
      val fake = Fake()
      val api = GoogleCalendar(config, fake)
      for
        _ <- api.subscribe("test-access", "piece@example.org")
        _ <- api.subscribe("test-access", "piece@example.org")
        _ = fake.hidden = true
        _ <- api.subscribe("test-access", "piece@example.org")
        _ = fake.denied = true
        refused <- api.subscribe("test-access", "piece@example.org").exit
      yield assertTrue(
        fake.log.count(_._1 == "POST") == 1,
        fake.log.count(_._1 == "PATCH") == 1,
        fake.log.forall(_._2.startsWith(Base + "/users/me/calendarList")),
        fake.log.head._2.endsWith("piece%40example.org"),
        refused.isFailure,
      )
    },
    test("sync edits and withdrawals affect only events marked by Dance") {
      val fake = Fake()
      val api = GoogleCalendar(config, fake)
      val feed = CalendarFeed.forPieces(Set(Butte.Uprising)).get
      fake.listing = """{"items":[
        {"id":"one","extendedProperties":{"private":{"billdingDance":"1","event":"opening","version":"old"}}},
        {"id":"two","extendedProperties":{"private":{"billdingDance":"1","event":"withdrawn"}}},
        {"id":"other","extendedProperties":{"private":{"event":"unrelated"}}}]}"""
      for
        _ <- api.sync("test-access", "a", feed)
      yield assertTrue(
        fake.log.count(x => x._1 == "PATCH" && x._2.endsWith("/one")) == 1,
        fake.log.filter(_._1 == "DELETE").map(_._2) == List(Base + "/calendars/a/events/two"),
        fake.posts.values.flatten.size == feed.events.size - 1,
        fake.posts.values.flatten.exists(_.contains(""""date":"2027-02-14"""")),
        fake.posts.values.flatten.exists(_.contains(""""dateTime":"2026-12-14T00:30:00Z"""")),
      )
    },
    test("rechecking an unchanged schedule leaves Google's events untouched") {
      val fake = Fake()
      val api = GoogleCalendar(config, fake)
      val feed = CalendarFeed.forPieces(Set(Butte.Disco)).get
      for
        _ <- api.sync("test-access", "a", feed)
        posted = fake.posts.values.flatten.toList
        _ = fake.listing = posted.zipWithIndex.map { (event, i) =>
          s"""{"id":"google$i",${event.drop(1)}"""
        }.mkString("""{"items":[""", ",", "]}")
        _ = fake.log = Nil
        _ <- api.sync("test-access", "a", feed)
      yield assertTrue(posted.nonEmpty, fake.log.map(_._1) == List("GET"))
    },
    test("a credential saved before Vault still opens") {
      import java.nio.charset.StandardCharsets.UTF_8
      import javax.crypto.{Cipher, Mac}
      import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}
      val mac = Mac.getInstance("HmacSHA256")
      mac.init(SecretKeySpec("test-key".getBytes(UTF_8), "HmacSHA256"))
      val iv = Array.tabulate[Byte](12)(_.toByte)
      val c  = Cipher.getInstance("AES/GCM/NoPadding")
      c.init(Cipher.ENCRYPT_MODE, SecretKeySpec(mac.doFinal("dance/google-publisher/v1".getBytes(UTF_8)), "AES"), GCMParameterSpec(128, iv))
      val old = java.util.Base64.getEncoder.encodeToString(iv ++ c.doFinal("refresh-me".getBytes(UTF_8)))
      for
        lock <- Semaphore.make(1)
        publisher = GooglePublisher(null, GoogleCalendar(config, Fake()), "test-key", lock)
      yield assertTrue(publisher.decrypt(old) == "refresh-me", publisher.decrypt(publisher.encrypt("new")) == "new")
    },
    test("organizer setup, published schedules, OAuth state and dancer consent are separate") {
      ZIO.scoped {
        val fake = Fake()
        val api = GoogleCalendar(config, fake)
        for
          ds <- TestDatabase.pool(DanceApp.Schema)
          lock <- Semaphore.make(1)
          publisher = GooglePublisher(ds, api, "test-key", lock)
          routes = GoogleSubscriptions(api, publisher).routes
          forbidden <- routes.runZIO(begin("connect"))
          early <- routes.runZIO(begin("uprising.ics"))
          organizer <- routes.runZIO(admin(begin("connect")))
          connected <- routes.runZIO(admin(callback(organizer)))
          privateState <- publisher.read
          _ = fake.scope = Sharing
          sharing <- routes.runZIO(admin(begin("publish")))
          published <- routes.runZIO(admin(callback(sharing)))
          publicState <- publisher.read
          _ <- publisher.publish("test-access")
          start <- routes.runZIO(begin("uprising.ics"))
          location = URL.decode(start.headers.get("Location").get).toOption.get
          bound = callback(start)
          _ = fake.scope = Subscribe
          invalid <- routes.runZIO(Request.get(bound.url)).flatMap(_.body.asString)
          canceled <- routes.runZIO(callback(start, "")).flatMap(_.body.asString)
          ok <- routes.runZIO(bound).flatMap(_.body.asString)
          finalState <- publisher.read
        yield assertTrue(
          forbidden.status == Status.Forbidden, early.status == Status.Forbidden,
          connected.status == Status.SeeOther, published.status == Status.SeeOther,
          organizer.headers.get("Location").exists(_.contains("calendar.app.created")),
          publisher.published(privateState).isEmpty, publisher.published(publicState).size == 3,
          !privateState("refresh").contains("test-refresh"), publicState == finalState,
          fake.calendarCount == 3, fake.posts.values.map(_.size).toList.sorted == List(15, 17, 24),
          fake.log.count(_._2.contains("/acl?")) == 3,
          Request.get(location).queryParam("scope").contains(Subscribe),
          Request.get(location).queryParam("access_type").contains("online"),
          invalid.contains("Please try again"), canceled.contains("No changes made"), ok.contains("You’re subscribed"),
          fake.log.count(_._2 == TokenUrl) == 3,
          fake.log.last._3.contains("dance1@group.calendar.google.com"),
        )
      }
    } @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore),
  )
