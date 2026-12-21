package co.wtf.openspaces.mcp

import co.wtf.openspaces.{Person, RoomSlot, SessionService, Topic, TopicId}
import co.wtf.openspaces.activities.*
import co.wtf.openspaces.discussions.*
import co.wtf.openspaces.hackathon.*
import co.wtf.openspaces.lighting_talks.*
import co.wtf.openspaces.lightning_talks.LightningTalkService
import co.wtf.openspaces.location.LocationAction
import com.jamesward.ziohttp.mcp.*
import neotype.unwrap
import zio.*
import zio.schema.*
import zio.schema.annotation.description

import java.time.{LocalDate, LocalDateTime, LocalTime}

/** Everything a person can do in the web app, as MCP tools, so an assistant can do it for them.
  *
  * Every tool acts as the signed-in caller (`OpenSpacesMcp.caller`) and goes through
  * [[SessionService.actFor]]: the same approval and admin checks as the app's WebSocket, the same
  * rules in the entity services (only a facilitator renames their topic, and so on), and the same
  * broadcast, so everyone's open app updates live and Slack hears about it.
  */
object WriteTools:

  /** What a write tool reports back. */
  case class ActionResult(
    @description("Whether the change was made.")
    done: Boolean,
    @description("What happened, or why it wasn't done.")
    message: String,
    @description("The id of what was created, if anything was.")
    id: Option[Long] = None,
  ) derives Schema

  // ---- Inputs ----

  case class NewTopic(
    @description("The topic to discuss, 5 to 100 characters.")
    title: String,
  ) derives Schema

  case class TopicVote(
    @description("Topic id, from list_topics or find_topics.")
    topicId: Long,
    @description("true for Interested, false for Not interested. A facilitator voting Not interested hands the topic on, or removes it if nobody else is interested.")
    interested: Boolean,
  ) derives Schema

  case class TopicRename(
    @description("Topic id. Only its facilitator may rename it.")
    topicId: Long,
    @description("The new title, 5 to 100 characters.")
    title: String,
  ) derives Schema

  case class TopicPlacement(
    @description("Topic id.")
    topicId: Long,
    @description("ISO date of the slot, e.g. 2026-03-03, from get_schedule.")
    day: String,
    @description("The slot's start time, e.g. 09:00 or 14:30, from get_schedule.")
    start: String,
    @description("Room name, from get_schedule.")
    room: String,
  ) derives Schema

  case class TopicRef(
    @description("Topic id.")
    topicId: Long,
  ) derives Schema

  case class TopicPair(
    @description("A scheduled topic's id.")
    topicId1: Long,
    @description("Another scheduled topic's id; the two trade rooms and times.")
    topicId2: Long,
  ) derives Schema

  case class TopicLock(
    @description("A scheduled topic's id.")
    topicId: Long,
    @description("true keeps the automatic scheduler from moving it; false lets it.")
    locked: Boolean,
  ) derives Schema

  case class NewActivity(
    @description("What and where, e.g. \"Snowshoe hike from the lodge\".")
    description: String,
    @description("When, in the event's local time: an ISO date and time such as 2026-03-03T19:30.")
    time: String,
  ) derives Schema

  case class ActivityInterest(
    @description("Activity id, from list_activities.")
    activityId: Long,
    @description("true to join, false to leave.")
    interested: Boolean,
  ) derives Schema

  case class ActivityEdit(
    @description("Activity id. Only its creator may change it.")
    activityId: Long,
    @description("New description. Omit to keep it.")
    description: Option[String],
    @description("New time, e.g. 2026-03-03T19:30. Omit to keep it.")
    time: Option[String],
  ) derives Schema

  case class ActivityRef(
    @description("Activity id. Only its creator may delete it.")
    activityId: Long,
  ) derives Schema

  case class TalkSignup(
    @description("true to sign up for a lightning talk, false to withdraw.")
    participating: Boolean,
  ) derives Schema

  case class NewProject(
    @description("Project title, 3 to 80 characters.")
    title: String,
  ) derives Schema

  case class ProjectRef(
    @description("Hackathon project id, from list_hackathon_projects.")
    projectId: Long,
  ) derives Schema

  case class ProjectRename(
    @description("Hackathon project id. Only its owner may rename it.")
    projectId: Long,
    @description("New title, 3 to 80 characters.")
    title: String,
  ) derives Schema

  case class LocationShare(
    @description("Latitude in degrees.")
    latitude: Double,
    @description("Longitude in degrees.")
    longitude: Double,
    @description("Accuracy in meters. Omit for 50.")
    accuracyMeters: Option[Double],
  ) derives Schema

  // ---- Shared pieces ----

  private def writeTool(name: String, destructive: Boolean = false, idempotent: Boolean = false) =
    McpTool(name).annotations(
      readOnly = OptBool.False,
      destructive = if destructive then OptBool.True else OptBool.False,
      idempotent = if idempotent then OptBool.True else OptBool.False,
      openWorld = OptBool.False,
    )

  private val me: IO[ToolError, Person] =
    OpenSpacesMcp.caller.get.someOrFail(ToolError("No signed-in user for this request."))

  private def valid[A](result: Either[String, A]): IO[ToolError, A] =
    ZIO.fromEither(result).mapError(ToolError(_))

  private def failed(e: Throwable): ToolError = ToolError(s"Couldn't save that: ${e.getMessage}")

  private val NotAllowed =
    "Not allowed: you need access to OpenSpaces (ask on its page; an admin grants it), and this may be for admins only."
  private val Refused =
    "The app turned this down: it may not be yours to change, or something changed meanwhile. Check the current state and try again."

  /** One action's results as an answer. `outcome` names a private (refused) result. */
  private def report[C](results: List[C], outcome: C => Option[String], done: String, id: List[C] => Option[Long] = (_: List[C]) => None): ActionResult =
    results.flatMap(outcome).headOption match
      case Some(problem) => ActionResult(false, problem)
      case None          => ActionResult(true, done, id(results))

  private def discussionOutcome(c: DiscussionActionConfirmed): Option[String] = c match
    case _: DiscussionActionConfirmed.Unauthorized => Some(NotAllowed)
    case _: DiscussionActionConfirmed.Rejected     => Some(Refused)
    case _                                         => None

  private def activityOutcome(c: ActivityActionConfirmed): Option[String] = c match
    case _: ActivityActionConfirmed.Unauthorized => Some(NotAllowed)
    case _: ActivityActionConfirmed.Rejected     => Some(Refused)
    case _                                       => None

  private def talkOutcome(c: LightningTalkActionConfirmed): Option[String] = c match
    case _: LightningTalkActionConfirmed.Unauthorized => Some(NotAllowed)
    case _: LightningTalkActionConfirmed.Rejected     => Some(Refused)
    case _                                            => None

  private def projectOutcome(c: HackathonProjectActionConfirmed): Option[String] = c match
    case _: HackathonProjectActionConfirmed.Unauthorized => Some(NotAllowed)
    case _: HackathonProjectActionConfirmed.Rejected     => Some(Refused)
    case _                                               => None

  private def discussion(action: Person => DiscussionAction, done: String, id: List[DiscussionActionConfirmed] => Option[Long] = _ => None) =
    for
      person  <- me
      results <- ZIO.serviceWithZIO[SessionService](_.actFor(person, action(person))).mapError(failed)
    yield report(results, discussionOutcome, done, id)

  private def activity(action: Person => ActivityAction, done: String, id: List[ActivityActionConfirmed] => Option[Long] = _ => None) =
    for
      person  <- me
      results <- ZIO.serviceWithZIO[SessionService](_.actFor(person, action(person))).mapError(failed)
    yield report(results, activityOutcome, done, id)

  private def talk(action: Person => LightningTalkAction, done: String) =
    for
      person  <- me
      results <- ZIO.serviceWithZIO[SessionService](_.actFor(person, action(person))).mapError(failed)
    yield report(results, talkOutcome, done)

  private def project(action: Person => HackathonProjectAction, done: String, id: List[HackathonProjectActionConfirmed] => Option[Long] = _ => None) =
    for
      person  <- me
      results <- ZIO.serviceWithZIO[SessionService](_.actFor(person, action(person))).mapError(failed)
    yield report(results, projectOutcome, done, id)

  private def topicIn(state: DiscussionState, id: Long): IO[ToolError, Discussion] =
    ZIO.fromOption(state.data.get(TopicId(id))).orElseFail(ToolError(s"No topic with id $id. Use list_topics or find_topics for ids."))

  /** The room and time named by a day, start time and room name, from the event's slots. */
  def findSlot(state: DiscussionState, day: String, start: String, room: String): Either[String, RoomSlot] =
    for
      date <- scala.util.Try(LocalDate.parse(day.trim)).toEither.left.map(_ => s"Not an ISO date: $day")
      time <- scala.util.Try(LocalTime.parse(start.trim.reverse.padTo(5, '0').reverse)).toEither.left.map(_ => s"Not a time like 09:00: $start")
      daySlots <- state.slots.find(_.date == date)
                    .toRight(s"No sessions on $date. Days: ${state.slots.map(_.date).mkString(", ")}")
      slot <- daySlots.slots.find(_.time.startTime.toLocalTime == time)
                .toRight(s"No session starts at $time on $date. Starts: ${daySlots.slots.map(_.time.startTime.toLocalTime).mkString(", ")}")
      found <- slot.rooms.find(_.name.equalsIgnoreCase(room.trim))
                 .toRight(s"No room called $room. Rooms: ${slot.rooms.map(_.name).mkString(", ")}")
    yield RoomSlot(found, slot.time)

  private def eventTime(raw: String): Either[String, LocalDateTime] =
    scala.util.Try(LocalDateTime.parse(raw.trim.replace(' ', 'T'))).toEither.left
      .map(_ => s"Not a date and time like 2026-03-03T19:30: $raw")

  // ---- Topics ----

  val proposeTopic =
    writeTool("propose_topic")
      .description("Propose a discussion topic, with the caller as its facilitator. It starts unscheduled.")
      .handle[SessionService, ToolError, NewTopic, ActionResult]: in =>
        valid(Topic.make(in.title.trim)).flatMap: topic =>
          discussion(
            DiscussionAction.Add(topic, _),
            s"Proposed \"${in.title.trim}\".",
            _.collectFirst { case DiscussionActionConfirmed.AddResult(d) => d.id.unwrap },
          )

  val voteOnTopic =
    writeTool("vote_on_topic", idempotent = true)
      .description("Vote on a topic as the caller: Interested or Not interested. Voting again changes the vote.")
      .handle[SessionService, ToolError, TopicVote, ActionResult]: in =>
        val position = if in.interested then VotePosition.Interested else VotePosition.NotInterested
        discussion(
          p => DiscussionAction.Vote(TopicId(in.topicId), Feedback(p, position)),
          s"Voted ${if in.interested then "Interested" else "Not interested"} on topic ${in.topicId}.",
        )

  val renameTopic =
    writeTool("rename_topic", idempotent = true)
      .description("Rename a topic the caller facilitates.")
      .handle[SessionService, ToolError, TopicRename, ActionResult]: in =>
        valid(Topic.make(in.title.trim)).flatMap: topic =>
          discussion(DiscussionAction.Rename(TopicId(in.topicId), topic, _), s"Renamed topic ${in.topicId}.")

  val scheduleTopic =
    writeTool("schedule_topic", idempotent = true)
      .description(
        "Put a topic in an empty room and time, or move it there. If another topic is already there, " +
          "use swap_topics instead. get_schedule lists the days, start times and rooms.",
      )
      .handle[SessionService & DiscussionStore, ToolError, TopicPlacement, ActionResult]: in =>
        for
          state  <- ZIO.serviceWithZIO[DiscussionStore](_.snapshot)
          topic  <- topicIn(state, in.topicId)
          target <- valid(findSlot(state, in.day, in.start, in.room))
          _      <- ZIO.foreachDiscard(state.data.values.find(d => d.roomSlot.contains(target) && d.id != topic.id))(other =>
                      ZIO.fail(ToolError(s"\"${other.topic.unwrap}\" (topic ${other.id.unwrap}) is already there. Use swap_topics to trade places, or pick another room."))
                    )
          result <- discussion(
                      DiscussionAction.SetRoomSlot(topic.id, topic.roomSlot, Some(target), _),
                      s"Scheduled \"${topic.topic.unwrap}\" in ${target.room.name}, ${target.timeSlot.startTime}.",
                    )
        yield result

  val unscheduleTopic =
    writeTool("unschedule_topic", idempotent = true)
      .description("Take a topic out of the schedule, back to unscheduled.")
      .handle[SessionService & DiscussionStore, ToolError, TopicRef, ActionResult]: in =>
        for
          state  <- ZIO.serviceWithZIO[DiscussionStore](_.snapshot)
          topic  <- topicIn(state, in.topicId)
          result <-
            if topic.roomSlot.isEmpty then ZIO.succeed(ActionResult(true, s"\"${topic.topic.unwrap}\" wasn't scheduled."))
            else discussion(DiscussionAction.SetRoomSlot(topic.id, topic.roomSlot, None, _), s"Unscheduled \"${topic.topic.unwrap}\".")
        yield result

  val swapTopics =
    writeTool("swap_topics")
      .description("Two scheduled topics trade rooms and times.")
      .handle[SessionService & DiscussionStore, ToolError, TopicPair, ActionResult]: in =>
        for
          state <- ZIO.serviceWithZIO[DiscussionStore](_.snapshot)
          one   <- topicIn(state, in.topicId1)
          two   <- topicIn(state, in.topicId2)
          slot1 <- ZIO.fromOption(one.roomSlot).orElseFail(ToolError(s"Topic ${in.topicId1} isn't scheduled; use schedule_topic."))
          slot2 <- ZIO.fromOption(two.roomSlot).orElseFail(ToolError(s"Topic ${in.topicId2} isn't scheduled; use schedule_topic."))
          result <- discussion(
                      DiscussionAction.SwapTopics(one.id, slot1, two.id, slot2, _),
                      s"Swapped \"${one.topic.unwrap}\" and \"${two.topic.unwrap}\".",
                    )
        yield result

  val lockTopicTime =
    writeTool("lock_topic_time", idempotent = true)
      .description("Admins only: keep a scheduled topic where it is (true), so the automatic scheduler leaves it, or release it (false).")
      .handle[SessionService & DiscussionStore, ToolError, TopicLock, ActionResult]: in =>
        for
          state  <- ZIO.serviceWithZIO[DiscussionStore](_.snapshot)
          topic  <- topicIn(state, in.topicId)
          result <- discussion(
                      DiscussionAction.SetLockedTimeslot(topic.id, topic.lockedTimeslot, in.locked, _),
                      s"${if in.locked then "Locked" else "Unlocked"} \"${topic.topic.unwrap}\".",
                    )
        yield result

  // ---- Activities ----

  val createActivity =
    writeTool("create_activity")
      .description("Propose a social activity at a time, with the caller as its creator and first member.")
      .handle[SessionService, ToolError, NewActivity, ActionResult]: in =>
        for
          description <- valid(ActivityDescription.make(in.description.trim))
          time        <- valid(eventTime(in.time))
          result      <- activity(
                           ActivityAction.Create(description, time, _),
                           s"Created \"${in.description.trim}\" at $time.",
                           _.collectFirst { case ActivityActionConfirmed.Created(a) => a.id.unwrap },
                         )
        // The one thing the app turns a new activity down for is its time.
        yield if result.message == Refused then result.copy(message = s"$time isn't during the event. get_schedule lists its days.") else result

  val setActivityInterest =
    writeTool("set_activity_interest", idempotent = true)
      .description("Join (true) or leave (false) an activity as the caller.")
      .handle[SessionService, ToolError, ActivityInterest, ActionResult]: in =>
        activity(
          ActivityAction.SetInterest(ActivityId(in.activityId), _, in.interested),
          s"${if in.interested then "Joined" else "Left"} activity ${in.activityId}.",
        )

  val updateActivity =
    writeTool("update_activity", idempotent = true)
      .description("Change the description or time of an activity the caller created.")
      .handle[SessionService & ActivityService, ToolError, ActivityEdit, ActionResult]: in =>
        for
          state       <- ZIO.serviceWithZIO[ActivityService](_.snapshot)
          current     <- ZIO.fromOption(state.activities.get(ActivityId(in.activityId)))
                           .orElseFail(ToolError(s"No activity with id ${in.activityId}. Use list_activities for ids."))
          description <- in.description.fold(ZIO.succeed(current.description))(d => valid(ActivityDescription.make(d.trim)))
          time        <- in.time.fold(ZIO.succeed(current.eventTime))(t => valid(eventTime(t)))
          result      <- activity(ActivityAction.Update(current.id, description, time, _), s"Updated activity ${in.activityId}.")
        yield result

  val deleteActivity =
    writeTool("delete_activity", destructive = true, idempotent = true)
      .description("Delete an activity the caller created.")
      .handle[SessionService, ToolError, ActivityRef, ActionResult]: in =>
        activity(ActivityAction.Delete(ActivityId(in.activityId), _), s"Deleted activity ${in.activityId}.")

  // ---- Lightning talks ----

  val setLightningTalk =
    writeTool("set_lightning_talk", idempotent = true)
      .description("Sign the caller up for a lightning talk (true) or withdraw (false). Nights and slots are drawn later.")
      .handle[SessionService, ToolError, TalkSignup, ActionResult]: in =>
        talk(
          LightningTalkAction.SetParticipation(_, in.participating),
          if in.participating then "Signed up for a lightning talk." else "Withdrew from lightning talks.",
        )

  val drawLightningTalks =
    writeTool("draw_lightning_talks")
      .description("Admins only: randomly draw speakers into the next lightning talk night's slots.")
      .handle[SessionService, ToolError, ActionResult]:
        talk(LightningTalkAction.DrawForNextNight(_), "Drew speakers for the next night.")

  // ---- Hackathon projects ----

  val createProject =
    writeTool("create_hackathon_project")
      .description("Propose a hackathon project, with the caller as its owner. Leaves any project the caller was in.")
      .handle[SessionService, ToolError, NewProject, ActionResult]: in =>
        valid(ProjectTitle.make(in.title.trim)).flatMap: title =>
          project(
            HackathonProjectAction.Create(title, _),
            s"Created \"${in.title.trim}\".",
            _.collectFirst { case HackathonProjectActionConfirmed.Created(p) => p.id.unwrap },
          )

  val joinProject =
    writeTool("join_hackathon_project", idempotent = true)
      .description("Join a hackathon project. A person is in one project at a time, so this leaves any other.")
      .handle[SessionService, ToolError, ProjectRef, ActionResult]: in =>
        project(HackathonProjectAction.Join(HackathonProjectId(in.projectId), _), s"Joined project ${in.projectId}.")

  val leaveProject =
    writeTool("leave_hackathon_project", idempotent = true)
      .description("Leave a hackathon project.")
      .handle[SessionService, ToolError, ProjectRef, ActionResult]: in =>
        project(HackathonProjectAction.Leave(HackathonProjectId(in.projectId), _), s"Left project ${in.projectId}.")

  val renameProject =
    writeTool("rename_hackathon_project", idempotent = true)
      .description("Rename a hackathon project the caller owns.")
      .handle[SessionService, ToolError, ProjectRename, ActionResult]: in =>
        valid(ProjectTitle.make(in.title.trim)).flatMap: title =>
          project(HackathonProjectAction.Rename(HackathonProjectId(in.projectId), title, _), s"Renamed project ${in.projectId}.")

  val deleteProject =
    writeTool("delete_hackathon_project", destructive = true, idempotent = true)
      .description("Delete a hackathon project the caller owns.")
      .handle[SessionService, ToolError, ProjectRef, ActionResult]: in =>
        project(HackathonProjectAction.Delete(HackathonProjectId(in.projectId), _), s"Deleted project ${in.projectId}.")

  // ---- Location ----

  val shareLocation =
    writeTool("share_location", idempotent = true)
      .description(
        "Show the caller on the app's \"Find your people\" map at a position, for a couple of hours " +
          "or until stop_sharing_location. Only share a position the user gave you for this.",
      )
      .handle[SessionService, ToolError, LocationShare, ActionResult]: in =>
        for
          _      <- ZIO.fail(ToolError("Latitude must be -90 to 90 and longitude -180 to 180."))
                      .unless(in.latitude.abs <= 90 && in.longitude.abs <= 180)
          person <- me
          ok     <- ZIO.serviceWithZIO[SessionService](
                      _.shareLocationFor(person, LocationAction.StartSharing(person, in.latitude, in.longitude, in.accuracyMeters.getOrElse(50.0))),
                    ).mapError(failed)
        yield if ok then ActionResult(true, "Sharing your location on the map.") else ActionResult(false, NotAllowed)

  val stopSharingLocation =
    writeTool("stop_sharing_location", idempotent = true)
      .description("Take the caller off the app's map.")
      .handle[SessionService, ToolError, ActionResult]:
        for
          person <- me
          ok     <- ZIO.serviceWithZIO[SessionService](_.shareLocationFor(person, LocationAction.StopSharing(person))).mapError(failed)
        yield if ok then ActionResult(true, "Stopped sharing your location.") else ActionResult(false, NotAllowed)
