package co.wtf.openspaces

import co.wtf.openspaces.auth.AuthenticatedTicketService
import co.wtf.openspaces.discussions.{Discussion, DiscussionActionConfirmed, DiscussionState, DiscussionStore}
import co.wtf.openspaces.mcp.OpenSpacesMcp
import co.wtf.openspaces.weather.WeatherService
import neotype.unwrap
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

/** The MCP write tools, through the real `/mcp` routes, each test on fresh in-memory state. */
object McpWriteSpec extends ZIOSpecDefault:

  private val slots = DiscussionState.example.slots
  private val time  = slots.head.slots.head
  private val slotA = RoomSlot(time.rooms(0), time.time)
  private val slotB = RoomSlot(time.rooms(1), time.time)

  private val alicesTopic =
    Discussion(Topic.unsafeMake("Alice's scheduled topic"), Person("alice"), TopicId(1), GlyphiconUtils.names(0), roomSlot = Some(slotA))
  private val bobsTopic =
    Discussion(Topic.unsafeMake("Bob's unscheduled topic"), Person("bob"), TopicId(2), GlyphiconUtils.names(1), roomSlot = None)
  private val state = DiscussionState(slots, Map(alicesTopic.id -> alicesTopic, bobsTopic.id -> bobsTopic))

  private def call(name: String, args: Json.Obj, user: String) =
    val body = Json.Obj(
      "jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(1), "method" -> Json.Str("tools/call"),
      "params" -> Json.Obj("name" -> Json.Str(name), "arguments" -> args),
    )
    val request = Request
      .post(URL(Path.root / "mcp"), Body.fromString(body.toJson))
      .addHeader(Header.ContentType(MediaType.application.json))
      .addHeader(Header.Accept(MediaType.application.json, MediaType.text.`event-stream`))
      .addHeader(Header.Custom("MCP-Protocol-Version", "2025-11-25"))
      .addHeader(Header.Authorization.Bearer(s"test_token_$user"))
    for
      response <- ZIO.environmentWithZIO[OpenSpacesMcp.Env](env =>
                    TestGate(OpenSpacesMcp.routes("https://openspaces.test").provideEnvironment(env)).runZIO(request)
                  )
      text     <- response.body.asString
      json     <- ZIO.fromEither(text.fromJson[Json]).mapError(e => new Exception(s"$e: $text"))
    yield json

  private def field(json: Json, path: String*): Option[Json] =
    path.foldLeft(Option(json))((acc, key) => acc.flatMap(_.asObject).flatMap(_.get(key)))

  private def done(json: Json): Boolean = field(json, "result", "structuredContent", "done").contains(Json.Bool(true))
  private def message(json: Json): String =
    field(json, "result", "structuredContent", "message").orElse(field(json, "result", "content"))
      .map(_.toJson).getOrElse(json.toJson)

  private val topics = ZIO.serviceWithZIO[DiscussionStore](_.snapshot).map(_.data)

  private val day   = slotB.timeSlot.startTime.toLocalDate.toString
  private val start = slotB.timeSlot.startTime.toLocalTime.toString

  override def spec = suite("MCP write tools")(
    test("an approved user sees the write tools") {
      val body = Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(1), "method" -> Json.Str("tools/list"), "params" -> Json.Obj())
      val request = Request.post(URL(Path.root / "mcp"), Body.fromString(body.toJson))
        .addHeader(Header.ContentType(MediaType.application.json))
        .addHeader(Header.Accept(MediaType.application.json, MediaType.text.`event-stream`))
        .addHeader(Header.Custom("MCP-Protocol-Version", "2025-11-25"))
        .addHeader(Header.Authorization.Bearer("test_token_carol"))
      for
        response <- ZIO.environmentWithZIO[OpenSpacesMcp.Env](env =>
                      TestGate(OpenSpacesMcp.routes("https://openspaces.test").provideEnvironment(env)).runZIO(request))
        text     <- response.body.asString
      yield assertTrue(
        List("propose_topic", "vote_on_topic", "schedule_topic", "swap_topics", "create_activity",
          "set_lightning_talk", "create_hackathon_project", "share_location").forall(text.contains),
      )
    },
    test("propose_topic adds a topic facilitated by the caller, and every open app hears of it") {
      ZIO.scoped(for
        // Listening before the call is made. Other tests share this SessionService and broadcast
        // too, so wait for this one's.
        updates <- ZIO.serviceWithZIO[SessionService](s => zio.stream.ZStream.fromHubScoped(s.updates))
        heard   <- updates.filter {
                     case WebSocketMessageFromServer.DiscussionActionConfirmedMessage(DiscussionActionConfirmed.AddResult(d)) =>
                       d.topic.unwrap == "Testing with MCP"
                     case _ => false
                   }.runHead.fork
        json    <- call("propose_topic", Json.Obj("title" -> Json.Str("Testing with MCP")), "carol")
        message <- heard.join.timeout(5.seconds).map(_.flatten)
        all     <- topics
        added    = all.values.find(_.topic.unwrap == "Testing with MCP")
      yield assertTrue(
        done(json),
        added.map(_.facilitator).contains(Person("carol")),
        field(json, "result", "structuredContent", "id").contains(Json.Num(added.get.id.unwrap)),
        message.exists {
          case WebSocketMessageFromServer.DiscussionActionConfirmedMessage(DiscussionActionConfirmed.AddResult(d)) => d.topic.unwrap == "Testing with MCP"
          case _ => false
        },
      ))
    },
    test("propose_topic checks the title like the app does") {
      for json <- call("propose_topic", Json.Obj("title" -> Json.Str("Hi")), "carol")
      yield assertTrue(field(json, "result", "isError").contains(Json.Bool(true)), json.toJson.contains("at least 5"))
    },
    test("vote_on_topic votes as the caller") {
      for
        json <- call("vote_on_topic", Json.Obj("topicId" -> Json.Num(2), "interested" -> Json.Bool(true)), "carol")
        all  <- topics
      yield assertTrue(done(json), all(TopicId(2)).interestedParties.exists(_.voter == Person("carol")))
    },
    test("the central MCP offers the same tools, and a call with string arguments acts as the caller") {
      val tools = OpenSpacesApp.agentTools.map(t => t.name -> t).toMap
      def central(name: String, args: Map[String, String], user: String) =
        ZIO.environmentWithZIO[OpenSpacesMcp.Env] { env =>
          val routes = TestGate(OpenSpacesMcp.routes("https://openspaces.test").provideEnvironment(env))
          val ctx = com.billding.platform.hosting.AppTool.Context("https://openspaces.test", req =>
            ZIO.scoped(routes.runZIO(req.addHeader(Header.Authorization.Bearer(s"test_token_$user")))
              .flatMap(_.body.asString)).mapError(_.toString))
          tools(name).run(ctx, args).either
        }
      for
        voted  <- central("vote_on_topic", Map("topicId" -> "2", "interested" -> "true"), "dave")
        typo   <- central("vote_on_topic", Map("topicId" -> "two", "interested" -> "true"), "dave")
        stolen <- central("rename_topic", Map("topicId" -> "2", "title" -> "Dave's takeover"), "dave")
        all    <- topics
      yield assertTrue(
        Set("propose_topic", "vote_on_topic", "schedule_topic", "find_topics", "weather_forecast", "share_location").subsetOf(tools.keySet),
        !tools.contains("set_chaos"), !tools.contains("live_ticket"), !tools.contains("list_topics"),
        tools("propose_topic").writes, !tools("find_topics").writes,
        tools("vote_on_topic").fields.find(_.name == "topicId").exists(f => !f.optional && f.example == "1"),
        voted.exists(_.contains("\"done\":true")),
        all(TopicId(2)).interestedParties.exists(_.voter == Person("dave")),
        typo == Left("topicId must be a whole number."),
        stolen.fold(_ => true, _.contains("\"done\":false")),
        all(TopicId(2)).topic.unwrap != "Dave's takeover",
      )
    },
    test("only the facilitator can rename a topic") {
      for
        carol <- call("rename_topic", Json.Obj("topicId" -> Json.Num(2), "title" -> Json.Str("Carol's takeover")), "carol")
        bob   <- call("rename_topic", Json.Obj("topicId" -> Json.Num(2), "title" -> Json.Str("Bob's better title")), "bob")
        all   <- topics
      yield assertTrue(!done(carol), done(bob), all(TopicId(2)).topic.unwrap == "Bob's better title")
    },
    test("schedule_topic fills an empty room, refuses an occupied one, and swap_topics trades places") {
      for
        taken   <- call("schedule_topic", Json.Obj("topicId" -> Json.Num(2), "day" -> Json.Str(day), "start" -> Json.Str(start), "room" -> Json.Str(slotA.room.name)), "carol")
        free    <- call("schedule_topic", Json.Obj("topicId" -> Json.Num(2), "day" -> Json.Str(day), "start" -> Json.Str(start), "room" -> Json.Str(slotB.room.name.toLowerCase)), "carol")
        afterB  <- topics
        swapped <- call("swap_topics", Json.Obj("topicId1" -> Json.Num(1), "topicId2" -> Json.Num(2)), "carol")
        after   <- topics
      yield assertTrue(
        taken.toJson.contains("swap_topics"),
        done(free),
        afterB(TopicId(2)).roomSlot.contains(slotB),
        done(swapped),
        after(TopicId(1)).roomSlot.contains(slotB),
        after(TopicId(2)).roomSlot.contains(slotA),
      )
    },
    test("schedule_topic names the rooms when one doesn't exist") {
      for json <- call("schedule_topic", Json.Obj("topicId" -> Json.Num(2), "day" -> Json.Str(day), "start" -> Json.Str(start), "room" -> Json.Str("Moon")), "carol")
      yield assertTrue(json.toJson.contains("No room called Moon"), json.toJson.contains(slotA.room.name))
    },
    test("lock_topic_time is for admins") {
      for
        carol <- call("lock_topic_time", Json.Obj("topicId" -> Json.Num(1), "locked" -> Json.Bool(true)), "carol")
        boss  <- call("lock_topic_time", Json.Obj("topicId" -> Json.Num(1), "locked" -> Json.Bool(true)), "boss")
        all   <- topics
      yield assertTrue(!done(carol), message(carol).contains("Not allowed"), done(boss), all(TopicId(1)).lockedTimeslot)
    },
    test("activities: create, then someone else joins") {
      // The test event runs from a day ago to a day from now.
      val soon = java.time.LocalDateTime.now().plusHours(2).withSecond(0).withNano(0).toString
      for
        outside <- call("create_activity", Json.Obj("description" -> Json.Str("Too late"), "time" -> Json.Str("2030-01-01T19:30")), "carol")
        created <- call("create_activity", Json.Obj("description" -> Json.Str("Snowshoe hike"), "time" -> Json.Str(soon)), "carol")
        id       = field(created, "result", "structuredContent", "id").get
        joined  <- call("set_activity_interest", Json.Obj("activityId" -> id, "interested" -> Json.Bool(true)), "dave")
        state   <- ZIO.serviceWithZIO[co.wtf.openspaces.activities.ActivityService](_.snapshot)
        hike     = state.activities.values.find(_.descriptionText == "Snowshoe hike")
      yield assertTrue(
        !done(outside),
        message(outside).contains("isn't during the event"),
        done(created),
        done(joined),
        hike.exists(_.creator == Person("carol")),
        hike.exists(_.hasMember(Person("dave"))),
      )
    },
    test("hackathon: create a project, another person joins it") {
      for
        created <- call("create_hackathon_project", Json.Obj("title" -> Json.Str("Robot barista")), "carol")
        id       = field(created, "result", "structuredContent", "id").get
        joined  <- call("join_hackathon_project", Json.Obj("projectId" -> id), "dave")
        state   <- ZIO.serviceWithZIO[co.wtf.openspaces.hackathon.HackathonProjectService](_.snapshot)
      yield assertTrue(
        done(created),
        done(joined),
        state.personCurrentProject(Person("dave")).map(_.title.unwrap).contains("Robot barista"),
      )
    },
    test("set_lightning_talk signs the caller up") {
      for
        json  <- call("set_lightning_talk", Json.Obj("participating" -> Json.Bool(true)), "carol")
        state <- ZIO.serviceWithZIO[co.wtf.openspaces.lightning_talks.LightningTalkService](_.snapshot)
      yield assertTrue(done(json), state.proposalForSpeaker(Person("carol")).isDefined)
    },
    test("share_location puts the caller on the map, and stop takes them off") {
      for
        shared  <- call("share_location", Json.Obj("latitude" -> Json.Num(39.6), "longitude" -> Json.Num(-106.4)), "carol")
        during  <- ZIO.serviceWithZIO[co.wtf.openspaces.location.LocationService](_.snapshot)
        stopped <- call("stop_sharing_location", Json.Obj(), "carol")
        after   <- ZIO.serviceWithZIO[co.wtf.openspaces.location.LocationService](_.snapshot)
      yield assertTrue(
        done(shared),
        during.locations.contains(Person("carol")),
        done(stopped),
        !after.locations.contains(Person("carol")),
      )
    },
  ).provide(
    InMemoryDiscussionDb.storeLayer(state),
    TestLayers.activityServiceLayer,
    TestLayers.lightningTalkServiceLayer,
    TestLayers.hackathonProjectServiceLayer,
    TestLayers.userRepositoryLayer,
    TestLayers.locationServiceLayer,
    TestLayers.slackNotifierLayer,
    TestLayers.confirmedActionRepositoryLayer,
    TestLayers.discussionRepositoryLayer,
    SessionService.layer,
    TestLayers.boardLayer,
    AuthenticatedTicketService.layer,
    TestChaosControl.layer,
    ZLayer.succeed[WeatherService]((_, _) => ZIO.succeed(Nil)),
    Scope.default,
  ) @@ TestAspect.withLiveClock
