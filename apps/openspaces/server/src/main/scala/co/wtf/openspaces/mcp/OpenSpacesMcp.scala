package co.wtf.openspaces.mcp

import co.wtf.openspaces.Person
import co.wtf.openspaces.activities.{Activity, ActivityService}
import co.wtf.openspaces.auth.AdminConfig
import co.wtf.openspaces.db.UserRepository
import co.wtf.openspaces.discussions.{Discussion, DiscussionState, DiscussionStore, VotePosition}
import co.wtf.openspaces.hackathon.{HackathonProject, HackathonProjectService}
import co.wtf.openspaces.lightning_talks.LightningTalkService
import co.wtf.openspaces.weather.{DailyForecast, WeatherService}
import co.wtf.openspaces.lighting_talks.{LightningTalkProposal, LightningTalkState}
import com.jamesward.ziohttp.mcp.*
import com.jamesward.ziohttp.mcp.auth.{AuthError, AuthorizationServer, McpAuth, Principal, ResourceUri, TokenVerifier}
import co.wtf.openspaces.auth.RequestIdentity
import neotype.unwrap
import zio.*
import zio.http.*
import zio.schema.*
import zio.schema.annotation.description

/** The MCP server at `/mcp`, so an assistant can answer questions about the event (what topics
  * are proposed, what's scheduled where, and which activities, lightning talks and hackathon
  * projects exist) and do anything the web app lets the caller do ([[WriteTools]]).
  *
  * Callers authenticate through central sign-in: the gate in front of `/mcp` only lets through
  * bearer tokens auth.<domain> issued for OpenSpaces' MCP, and says who the caller is. Here the
  * caller must also be an approved user or an admin, like the WebSocket. Tools that answer "my
  * ..." questions, and every write, use the caller from [[caller]].
  */
object OpenSpacesMcp:

  /** Everything the MCP routes need. */
  type Env = UserRepository & AdminConfig & DiscussionStore & ActivityService &
    LightningTalkService & HackathonProjectService & WeatherService & co.wtf.openspaces.auth.AuthenticatedTicketService &
    co.wtf.openspaces.ChaosControl & co.wtf.openspaces.SessionService

  /** The person whose token is on the current request, for tools that answer "my ..." questions.
    * zio-http-mcp only fills in `ctx.principal` in OAuth mode (`.auth(...)`), which GitHub tokens
    * don't fit, so the routes resolve the token themselves and set this for the request.
    */
  // Defined first: the tools below use it while the object initializes.
  val caller: FiberRef[Option[Person]] =
    Unsafe.unsafe(implicit unsafe => FiberRef.unsafe.make(Option.empty[Person]))

  // ---- Outputs: flat views of the shared state, shaped for an LLM rather than the UI ----

  case class TopicView(
    id: Long,
    title: String,
    facilitator: String,
    interested: Int,
    notInterested: Int,
    scheduledAt: Option[SlotView],
    lockedTimeslot: Boolean,
    slackThreadUrl: Option[String],
  ) derives Schema

  case class SlotView(day: String, start: String, end: String, room: String) derives Schema

  case class Topics(topics: List[TopicView]) derives Schema

  case class ScheduledRoom(room: String, capacity: Int, topic: Option[String], facilitator: Option[String]) derives Schema
  case class ScheduledTime(start: String, end: String, rooms: List[ScheduledRoom]) derives Schema
  case class ScheduleDay(day: String, times: List[ScheduledTime]) derives Schema
  case class Schedule(days: List[ScheduleDay]) derives Schema

  case class ActivityView(id: Long, description: String, creator: String, eventTime: String, members: List[String], slackThreadUrl: Option[String])
      derives Schema
  case class Activities(activities: List[ActivityView]) derives Schema

  case class LightningTalkView(id: Long, speaker: String, night: Option[String], slot: Option[Int], slackThreadUrl: Option[String]) derives Schema
  case class LightningTalks(talks: List[LightningTalkView]) derives Schema

  case class ProjectView(id: Long, title: String, owner: String, members: List[String], slackThreadUrl: Option[String]) derives Schema
  case class Projects(projects: List[ProjectView]) derives Schema

  case class MySchedule(
    @description("The caller's GitHub login.")
    you: String,
    @description("Topics you facilitate.")
    facilitating: List[TopicView],
    @description("Other topics you voted Interested in.")
    interestedIn: List[TopicView],
    @description("Activities you created or joined.")
    activities: List[ActivityView],
    lightningTalk: Option[LightningTalkView],
    hackathonProject: Option[ProjectView],
  ) derives Schema

  // ---- Inputs ----

  case class TopicFilter(
    @description("Only topics with a room and time (true), only unscheduled ones (false), or all (omit).")
    scheduled: Option[Boolean],
  ) derives Schema

  case class TopicQuery(
    @description("Words to look for in topic titles and facilitator names, e.g. \"kubernetes testing\". Every word must match; case is ignored.")
    query: String,
  ) derives Schema

  case class WeatherQuery(
    @description("First day, ISO date such as 2026-03-03. Omit for today (event time zone).")
    start: Option[String],
    @description("Number of days, 1 to 16. Omit for 7.")
    days: Option[Int],
  ) derives Schema

  case class WeatherForecast(days: List[DailyForecast]) derives Schema

  case class DayFilter(
    @description("ISO date, e.g. 2026-03-03. Omit for every day.")
    day: Option[String],
  ) derives Schema

  // ---- Conversions ----

  private def slotView(discussion: Discussion): Option[SlotView] =
    discussion.roomSlot.map: rs =>
      SlotView(
        rs.timeSlot.startTime.toLocalDate.toString,
        rs.timeSlot.startTime.toLocalTime.toString,
        rs.timeSlot.endTime.toLocalTime.toString,
        rs.room.name,
      )

  private def topicView(d: Discussion): TopicView =
    TopicView(
      id = d.id.unwrap,
      title = d.topic.unwrap,
      facilitator = d.facilitatorDisplayName.getOrElse(d.facilitator.unwrap),
      interested = d.interestedParties.count(_.position == VotePosition.Interested),
      notInterested = d.interestedParties.count(_.position == VotePosition.NotInterested),
      scheduledAt = slotView(d),
      lockedTimeslot = d.lockedTimeslot,
      slackThreadUrl = d.slackThreadUrl,
    )

  def topics(state: DiscussionState, scheduled: Option[Boolean]): Topics =
    Topics(
      state.data.values.toList
        .filter(d => scheduled.forall(_ == d.roomSlot.isDefined))
        .sortBy(d => (d.roomSlot.map(_.timeSlot.startTime.toString).getOrElse("~"), -d.interestedParties.size, d.id.unwrap))
        .map(topicView),
    )

  /** Topics whose title or facilitator contains every word of `query`, ignoring case. */
  def findTopics(state: DiscussionState, query: String): Topics =
    val words = query.toLowerCase.split("\\s+").filter(_.nonEmpty).toList
    val sorted = topics(state, scheduled = None).topics
    Topics(sorted.filter(t => words.forall(w => s"${t.title} ${t.facilitator}".toLowerCase.contains(w))))

  private def activityView(a: Activity): ActivityView =
    ActivityView(a.id.unwrap, a.descriptionText, a.creatorName, a.eventTime.toString, a.members.map(_.person.unwrap), a.slackThreadUrl)

  private def talkView(p: LightningTalkProposal): LightningTalkView =
    LightningTalkView(p.id.unwrap, p.speakerName, p.assignment.map(_.night.toString), p.assignment.map(_.slot.unwrap), p.slackThreadUrl)

  private def projectView(p: HackathonProject): ProjectView =
    ProjectView(p.id.unwrap, p.title.unwrap, p.ownerDisplayName.getOrElse(p.owner.unwrap), p.members.map(_.person.unwrap), p.slackThreadUrl)

  /** Everything `person` is part of, in time order where there is a time. */
  def mySchedule(
    person: Person,
    discussions: DiscussionState,
    activities: co.wtf.openspaces.activities.ActivityState,
    talks: LightningTalkState,
    projects: co.wtf.openspaces.hackathon.HackathonProjectState,
  ): MySchedule =
    val all = discussions.data.values.toList
      .sortBy(d => (d.roomSlot.map(_.timeSlot.startTime.toString).getOrElse("~"), d.id.unwrap))
    val (facilitating, others) = all.partition(_.facilitator == person)
    MySchedule(
      you = person.unwrap,
      facilitating = facilitating.map(topicView),
      interestedIn = others
        .filter(_.interestedParties.exists(f => f.voter == person && f.position == VotePosition.Interested))
        .map(topicView),
      activities = activities.activities.values.toList
        .filter(a => a.creator == person || a.hasMember(person))
        .sortBy(_.eventTime.toString)
        .map(activityView),
      lightningTalk = talks.proposalForSpeaker(person).map(talkView),
      hackathonProject = projects.personCurrentProject(person).map(projectView),
    )

  def schedule(state: DiscussionState, day: Option[String]): Schedule =
    val byRoomSlot = state.data.values.flatMap(d => d.roomSlot.map(_ -> d)).toMap
    Schedule(
      state.slots
        .filter(daySlots => day.forall(_ == daySlots.date.toString))
        .map: daySlots =>
          ScheduleDay(
            daySlots.date.toString,
            daySlots.slots.map: forAllRooms =>
              ScheduledTime(
                forAllRooms.time.startTime.toLocalTime.toString,
                forAllRooms.time.endTime.toLocalTime.toString,
                forAllRooms.rooms.map: room =>
                  val d = byRoomSlot.get(co.wtf.openspaces.RoomSlot(room, forAllRooms.time))
                  ScheduledRoom(
                    room.name,
                    room.capacity,
                    d.map(_.topic.unwrap),
                    d.map(x => x.facilitatorDisplayName.getOrElse(x.facilitator.unwrap)),
                  ),
              ),
          ),
    )

  // ---- Tools ----

  /** Every tool here only reads in-memory state. */
  private def readOnlyTool(name: String) =
    McpTool(name).annotations(readOnly = OptBool.True, destructive = OptBool.False, openWorld = OptBool.False)

  val listTopics =
    readOnlyTool("list_topics")
      .description("Open-space discussion topics with facilitator, vote counts and, if scheduled, the room and time.")
      .handle[DiscussionStore, Nothing, TopicFilter, Topics]: filter =>
        ZIO.serviceWithZIO[DiscussionStore](_.snapshot).map(topics(_, filter.scheduled))

  val findTopicsTool =
    readOnlyTool("find_topics")
      .description("Search topics by words in the title or facilitator name. Cheaper than list_topics for a specific subject.")
      .handle[DiscussionStore, Nothing, TopicQuery, Topics]: q =>
        ZIO.serviceWithZIO[DiscussionStore](_.snapshot).map(findTopics(_, q.query))

  val getMySchedule =
    readOnlyTool("my_schedule")
      .description(
        "Everything the signed-in user (the owner of the GitHub token) is part of: topics they facilitate, " +
          "topics they voted Interested in, activities, their lightning talk and hackathon project.",
      )
      .handle[DiscussionStore & ActivityService & LightningTalkService & HackathonProjectService, ToolError, MySchedule]:
        for
          person      <- caller.get.someOrFail(ToolError("No signed-in user for this request."))
          discussions <- ZIO.serviceWithZIO[DiscussionStore](_.snapshot)
          activities  <- ZIO.serviceWithZIO[ActivityService](_.snapshot)
          talks       <- ZIO.serviceWithZIO[LightningTalkService](_.snapshot)
          projects    <- ZIO.serviceWithZIO[HackathonProjectService](_.snapshot)
        yield mySchedule(person, discussions, activities, talks, projects)

  val weatherForecast =
    readOnlyTool("weather_forecast")
      .description(
        "Daily weather forecast at the event location (high/low °F, precipitation, snowfall, wind), " +
          "about 16 days ahead at most. Useful with list_activities for planning outdoor activities.",
      )
      .annotations(openWorld = OptBool.True)
      .handle[WeatherService, ToolError, WeatherQuery, WeatherForecast]: q =>
        for
          today <- Clock.instant.map(_.atZone(co.wtf.openspaces.discussions.SchedulingService.conferenceZone).toLocalDate)
          start <- q.start match
                     case None      => ZIO.succeed(today)
                     case Some(raw) =>
                       ZIO.attempt(java.time.LocalDate.parse(raw.trim)).orElseFail(ToolError(s"Not an ISO date: $raw"))
          days   = q.days.getOrElse(7).max(1).min(16)
          result <- ZIO.serviceWithZIO[WeatherService](_.dailyForecast(start, days)).mapError(ToolError(_))
        yield WeatherForecast(result)

  case class ChaosRequest(
    @description("schedule: a random schedule change every 10 seconds; full: random votes, topics and activities about every second; hackathon: random hackathon project changes.")
    mode: String,
    @description("true to start, false to stop.")
    on: Boolean,
  ) derives Schema

  case class ChaosStatus(schedule: Boolean, full: Boolean, hackathon: Boolean) derives Schema

  val setChaos =
    McpTool("set_chaos")
      .description("Admins only: turn the app's chaos modes on or off, to watch the schedule change live (demos, testing).")
      .annotations(readOnly = OptBool.False, destructive = OptBool.False, idempotent = OptBool.True, openWorld = OptBool.False)
      .handle[co.wtf.openspaces.ChaosControl & AdminConfig, ToolError, ChaosRequest, ChaosStatus]: request =>
        import co.wtf.openspaces.ChaosControl
        for
          who   <- caller.get
          admin <- ZIO.serviceWith[AdminConfig](config => who.exists(p => config.isAdmin(p.unwrap)))
          _     <- ZIO.fail(ToolError("Only OpenSpaces admins can change chaos modes.")).unless(admin)
          mode  <- ZIO.fromOption(ChaosControl.Mode.values.find(_.toString.equalsIgnoreCase(request.mode.trim)))
                     .orElseFail(ToolError(s"Unknown mode '${request.mode}': use schedule, full or hackathon."))
          now   <- ZIO.serviceWithZIO[ChaosControl](_.set(mode, request.on))
        yield ChaosStatus(now.schedule, now.full, now.hackathon)

  val getSchedule =
    readOnlyTool("get_schedule")
      .description("The open-space schedule grid: every day, time slot and room, with the topic in each room if any.")
      .handle[DiscussionStore, Nothing, DayFilter, Schedule]: filter =>
        ZIO.serviceWithZIO[DiscussionStore](_.snapshot).map(schedule(_, filter.day))

  val listActivities =
    readOnlyTool("list_activities")
      .description("Social activities people have proposed, with time, creator and who has joined.")
      .handle[ActivityService, Nothing, Activities]:
        ZIO.serviceWithZIO[ActivityService](_.snapshot).map: state =>
          Activities(
            state.activities.values.toList
              .sortBy(_.eventTime.toString)
              .map(activityView),
          )

  val listLightningTalks =
    readOnlyTool("list_lightning_talks")
      .description("Lightning talk proposals, with the night and slot for those already assigned.")
      .handle[LightningTalkService, Nothing, LightningTalks]:
        ZIO.serviceWithZIO[LightningTalkService](_.snapshot).map: state =>
          LightningTalks(
            state.proposals.values.toList
              .sortBy(p => (p.assignment.map(_.night.ordinal).getOrElse(Int.MaxValue), p.assignment.map(_.slot.unwrap).getOrElse(0)))
              .map(talkView),
          )

  val listHackathonProjects =
    readOnlyTool("list_hackathon_projects")
      .description("Hackathon projects with their owner and members.")
      .handle[HackathonProjectService, Nothing, Projects]:
        ZIO.serviceWithZIO[HackathonProjectService](_.snapshot).map: state =>
          Projects(
            state.projects.values.toList
              .sortBy(_.createdAtEpochMs)
              .map(projectView),
          )

  /** The Apps extension (SEP-1865), declared so hosts that render views offer show_schedule's. */
  private val appsExtension: McpExtensions[Any] =
    McpExtensions(McpApps.serverExtension).fold(e => throw IllegalStateException(e.toString), identity)

  /** @param baseUrl the web app's public URL, where the schedule view loads its script and styles
    * @param events  schedule change events (none in tests that don't need them)
    */
  def server(baseUrl: String, events: Option[McpExtensions[Any]] = None) =
    val scheduleApp = ScheduleApp(baseUrl)
    val extensions = events.fold(appsExtension)(e => (appsExtension ++ e).fold(err => throw IllegalStateException(err.toString), identity))
    McpServer("openspaces", "1.0.0")
      .auth(gateAuth(baseUrl))
      .withExtensions(extensions)
      .instructions(
        "An open-space unconference: proposed discussion topics and their votes, the room/time " +
          "schedule, social activities, lightning talks and hackathon projects. " +
          "Times are the event's local time. For questions about the user's own plans (\"my sessions\", " +
          "\"what am I in\"), use my_schedule; it knows who the user is from their token. To show the " +
          "schedule itself, use show_schedule. The other tools act as the user, exactly as they could in " +
          "the app: propose and vote on topics, schedule them, create and join activities and hackathon " +
          "projects, sign up for a lightning talk. Everyone sees the change at once, so do what the user " +
          "asked and no more. The list tools give the ids the write tools take.",
      )
      .tool(scheduleApp.showSchedule)
      .tool(scheduleApp.scheduleState)
      .tool(scheduleApp.liveTicket)
      .tool(setChaos)
      .resource(scheduleApp.view)
      .tool(getMySchedule)
      .tool(findTopicsTool)
      .tool(listTopics)
      .tool(getSchedule)
      .tool(weatherForecast)
      .tool(listActivities)
      .tool(listLightningTalks)
      .tool(listHackathonProjects)
      // Writes: everything the web app lets the caller do.
      .tool(WriteTools.proposeTopic)
      .tool(WriteTools.voteOnTopic)
      .tool(WriteTools.renameTopic)
      .tool(WriteTools.scheduleTopic)
      .tool(WriteTools.unscheduleTopic)
      .tool(WriteTools.swapTopics)
      .tool(WriteTools.lockTopicTime)
      .tool(WriteTools.createActivity)
      .tool(WriteTools.setActivityInterest)
      .tool(WriteTools.updateActivity)
      .tool(WriteTools.deleteActivity)
      .tool(WriteTools.setLightningTalk)
      .tool(WriteTools.drawLightningTalks)
      .tool(WriteTools.createProject)
      .tool(WriteTools.joinProject)
      .tool(WriteTools.leaveProject)
      .tool(WriteTools.renameProject)
      .tool(WriteTools.deleteProject)
      .tool(WriteTools.shareLocation)
      .tool(WriteTools.stopSharingLocation)

  /** zio-http-mcp fills in `ctx.principal` (which, among other things, owns webhook
    * subscriptions) only in OAuth mode. The gate has done the real OAuth, so [[routes]] hands the
    * server the verified person as a marker token, which is all this accepts. It always replaces
    * the caller's Authorization header, so nothing a client sends gets here as-is.
    */
  private val GateMarker = "openspaces-gate:"

  private def gateAuth(baseUrl: String): McpAuth[Any] =
    val resource = s"${baseUrl.stripSuffix("/")}/mcp"
    McpAuth(
      AuthorizationServer(baseUrl),
      TokenVerifier.fromFunction[Any](raw =>
        if raw.startsWith(GateMarker) then
          ZIO.succeed(Principal(Some(raw.stripPrefix(GateMarker)), None, Set.empty, Set(resource), None, None, raw, zio.json.ast.Json.Obj()))
        else ZIO.fail(AuthError.Invalid("calls must come through central sign-in"))
      ),
    ).withResourceUri(ResourceUri.unsafe(resource))

  /** Approved users and admins only, as for the WebSocket. */
  def isAllowed(person: Person): URIO[UserRepository & AdminConfig, Boolean] =
    ZIO.serviceWith[AdminConfig](_.isAdmin(person.unwrap)).flatMap: admin =>
      if admin then ZIO.succeed(true) else ZIO.serviceWithZIO[UserRepository](_.isApproved(person.unwrap)).orElseSucceed(false)

  private def refuse(message: String): Response =
    Response.json(s"""{"error":"forbidden","error_description":${zio.json.ast.Json.Str(message).toString}}""").status(Status.Forbidden)

  /** `/mcp`. The gate has checked the token; this checks OpenSpaces' own approval list and sets
    * [[caller]] for the tools.
    */
  def routes(baseUrl: String, events: Option[McpExtensions[Any]] = None) =
    server(baseUrl, events).statelessRoutes
      .transform(handler =>
        Handler.fromFunctionZIO[Request](request =>
          RequestIdentity.personOf(request) match
            case None => ZIO.succeed(refuse("No signed-in person for this request."))
            case Some(person) =>
              isAllowed(person).flatMap(allowed =>
                if !allowed then ZIO.succeed(refuse(s"${person.unwrap} isn't approved for OpenSpaces yet. Sign in to the app to request access."))
                else
                  val marked = request.removeHeader(Header.Authorization).addHeader(Header.Authorization.Bearer(GateMarker + person.unwrap))
                  ZIO.scoped(caller.locally(Some(person))(handler(marked)))
              )
        )
      )
