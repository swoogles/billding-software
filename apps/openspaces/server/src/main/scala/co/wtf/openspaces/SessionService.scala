package co.wtf.openspaces

import co.wtf.openspaces.auth.{Access, AuthenticatedTicketService, RequestIdentity, TicketGrant}
import co.wtf.openspaces.db.{Board, ConfirmedActionRepository, DiscussionRepository, UserRepository}
import co.wtf.openspaces.discussions.{DiscussionAction, DiscussionActionConfirmed, DiscussionState, DiscussionStore}
import co.wtf.openspaces.hackathon.*
import co.wtf.openspaces.lightning_talks.LightningTalkService
import co.wtf.openspaces.lighting_talks.*
import co.wtf.openspaces.activities.*
import co.wtf.openspaces.location.*
import co.wtf.openspaces.slack.SlackNotifier
import co.wtf.openspaces.chaos.{ActivityChaos, DiscussionChaos, HackathonProjectChaos, LightningTalkChaos}
import zio.*
import zio.direct.*
import zio.json.*
import WebSocketMessageFromClient.*
import WebSocketMessageFromServer.*

/** connected: authenticated channels, mapped to what their ticket was issued for. */
private case class ChannelRegistry(
  // Schedule viewers receive schedule broadcasts but have no actor for writes.
  connected: Map[OpenSpacesServerChannel, Option[TicketGrant]],
  pending: Map[OpenSpacesServerChannel, Vector[WebSocketMessageFromServer]],
)

/** Central session/connection manager for WebSocket clients.
  *
  * Responsibilities:
  * - WebSocket channel registry (connected clients, pending messages)
  * - Initial state sync on connect (discussions, lightning talks, hackathon projects)
  * - Broadcast hub for all confirmed actions to connected clients + Slack
  *
  * All entity-specific services (DiscussionStore, LightningTalkService, HackathonProjectService)
  * route their broadcasts through this service to ensure consistent delivery.
  */
case class SessionService(
  channelRegistry: Ref[ChannelRegistry],
  slackReplyCounts: Ref[SlackReplyCounts],
  discussionStore: DiscussionStore,
  lightningTalkService: LightningTalkService,
  hackathonProjectService: HackathonProjectService,
  activityService: ActivityService,
  locationService: LocationService,
  authenticatedTicketService: AuthenticatedTicketService,
  slackNotifier: SlackNotifier,
  confirmedActionRepository: ConfirmedActionRepository,
  userRepository: UserRepository,
  discussionRepository: DiscussionRepository,
  channelToUser: Ref[Map[OpenSpacesServerChannel, Person]],
  updates: Hub[WebSocketMessageFromServer],
  board: Board,
  /** Held from changing something, or loading it, until every page has been told, so they hear of changes in order. */
  telling: Semaphore):

  /** Every message broadcast to WebSocket clients, published after the server's in-memory state
    * has applied it. MCP events (`mcp.ScheduleEvents`) follow this to react like a connected client.
    */
  def serverUpdates: zio.stream.UStream[WebSocketMessageFromServer] =
    zio.stream.ZStream.fromHub(updates)


  def handleMessage(
    message: WebSocketMessageFromClient,
    channel: OpenSpacesServerChannel,
  ): ZIO[Any, Throwable, Unit] =
    message match
      case TicketMessage(ticket) =>
        handleTicket(ticket, channel)
      case DiscussionActionMessage(action)       => handleEntityAction(discussions, channel, action)
      case LightningTalkActionMessage(action)    => handleEntityAction(lightningTalks, channel, action)
      case HackathonProjectActionMessage(action) => handleEntityAction(hackathonProjects, channel, action)
      case ActivityActionMessage(action)         => handleEntityAction(activities, channel, action)
      case LocationActionMessage(locationAction) =>
        // Only the connection's own user may share their location; ignore anything else.
        channelRegistry.get.flatMap { reg =>
          ZIO.when(reg.connected.get(channel).flatten.exists(_.owner == locationAction.actor))(
            handleLocationAction(channel, locationAction),
          ).unit
        }

  /** How SessionService routes one entity type's actions: authorize, apply, then
    * send rejections to the requester only and broadcast everything else (plus Slack).
    */
  private final case class EntityChannel[A <: ActorAction, C](
    wrap: C => WebSocketMessageFromServer,
    unauthorized: A => C,
    /** Rejected/Unauthorized results go only to the requesting channel. */
    isPrivate: C => Boolean,
    applyAction: A => Task[List[C]],
    notifySlack: (C, C => Task[Unit]) => Task[Unit],
    slackLabel: String,
  )

  private val discussions = EntityChannel[DiscussionAction, DiscussionActionConfirmed](
    wrap = DiscussionActionConfirmedMessage(_),
    unauthorized = DiscussionActionConfirmed.Unauthorized(_),
    isPrivate = {
      case _: DiscussionActionConfirmed.Rejected | _: DiscussionActionConfirmed.Unauthorized => true
      case _                                                                               => false
    },
    applyAction = discussionStore.applyAction(_).map(List(_)),
    notifySlack = slackNotifier.notifyDiscussion,
    slackLabel = "discussion",
  )

  private val lightningTalks = EntityChannel[LightningTalkAction, LightningTalkActionConfirmed](
    wrap = LightningTalkActionConfirmedMessage(_),
    unauthorized = LightningTalkActionConfirmed.Unauthorized(_),
    isPrivate = {
      case _: LightningTalkActionConfirmed.Rejected | _: LightningTalkActionConfirmed.Unauthorized => true
      case _                                                                                     => false
    },
    applyAction = lightningTalkService.applyAction(_).map(List(_)),
    notifySlack = slackNotifier.notifyLightning,
    slackLabel = "lightning",
  )

  private val hackathonProjects = EntityChannel[HackathonProjectAction, HackathonProjectActionConfirmed](
    wrap = HackathonProjectActionConfirmedMessage(_),
    unauthorized = HackathonProjectActionConfirmed.Unauthorized(_),
    isPrivate = {
      case _: HackathonProjectActionConfirmed.Rejected | _: HackathonProjectActionConfirmed.Unauthorized => true
      case _                                                                                           => false
    },
    applyAction = hackathonProjectService.applyAction,
    notifySlack = slackNotifier.notifyHackathonProject,
    slackLabel = "hackathon",
  )

  private val activities = EntityChannel[ActivityAction, ActivityActionConfirmed](
    wrap = ActivityActionConfirmedMessage(_),
    unauthorized = ActivityActionConfirmed.Unauthorized(_),
    isPrivate = {
      case _: ActivityActionConfirmed.Rejected | _: ActivityActionConfirmed.Unauthorized => true
      case _                                                                           => false
    },
    applyAction = activityService.applyAction(_).map(List(_)),
    notifySlack = slackNotifier.notifyActivity,
    slackLabel = "activity",
  )

  private def handleEntityAction[A <: ActorAction, C](
    entity: EntityChannel[A, C],
    channel: OpenSpacesServerChannel,
    action: A,
  ): Task[Unit] =
    isTicketedActionAuthorized(channel, action).flatMap { authorized =>
      if authorized then
        applyAndPublish(entity, action, Some(channel)).unit
      else
        channel.send(entity.wrap(entity.unauthorized(action))).ignore
    }

  /** Applies it and delivers each result: privately to the source channel, or to everyone plus Slack. */
  private def applyAndPublish[A <: ActorAction, C](
    entity: EntityChannel[A, C],
    action: A,
    sourceChannel: Option[OpenSpacesServerChannel],
  ): Task[List[C]] =
    for
      results <- telling.withPermit(
        entity.applyAction(action).tap(ZIO.foreachDiscard(_)(result => tellAll(entity.wrap(result)).unless(entity.isPrivate(result)))),
      )
      _ <- ZIO.foreachDiscard(results)(result =>
        if entity.isPrivate(result) then ZIO.foreachDiscard(sourceChannel)(_.send(entity.wrap(result)).ignore)
        else
          entity
            .notifySlack(result, followUp => broadcastToAll(entity.wrap(followUp)))
            .catchAll(err => ZIO.logError(s"Slack ${entity.slackLabel} notification failed (non-fatal): $err")),
      )
    yield results

  // Chaos mode: generate a random action from current state, then run it through
  // the same apply/publish path as a client action (but without authorization).

  private def runChaos[A <: ActorAction, C](entity: EntityChannel[A, C], action: A): Task[List[C]] =
    applyAndPublish(entity, action, None)

  def randomDiscussionAction: Task[List[DiscussionActionConfirmed]] =
    discussionStore.snapshot.flatMap(DiscussionChaos.randomAction).flatMap(runChaos(discussions, _))

  def randomLightningAction: Task[List[LightningTalkActionConfirmed]] =
    lightningTalkService.snapshot.flatMap(LightningTalkChaos.randomAction).flatMap(runChaos(lightningTalks, _))

  def randomHackathonAction: Task[List[HackathonProjectActionConfirmed]] =
    hackathonProjectService.snapshot
      .flatMap(HackathonProjectChaos.randomAction)
      .flatMap(ZIO.foreach(_)(runChaos(hackathonProjects, _)).map(_.toList.flatten))

  def randomActivityAction: Task[List[ActivityActionConfirmed]] =
    for
      current <- activityService.snapshot
      window  <- activityService.allowedEventWindow
      action  <- ActivityChaos.randomAction(current, window)
      results <- runChaos(activities, action)
    yield results

  /** Random schedule-only action (move/swap/unschedule). */
  def randomScheduleAction: Task[List[DiscussionActionConfirmed]] =
    discussionStore.snapshot
      .flatMap(DiscussionChaos.randomScheduleAction)
      .flatMap(ZIO.foreach(_)(runChaos(discussions, _)).map(_.toList.flatten))

  /** Delete all topics using the standard delete logic (broadcasts to all clients).
    * Also truncates the confirmed_actions log.
    */
  def deleteAllTopics: Task[Int] =
    for
      state <- discussionStore.snapshot
      topicIds = state.data.keys.toList
      _ <- ZIO.foreachDiscard(topicIds) { topicId =>
        for
          result <- discussionStore.applyAction(DiscussionAction.Delete(topicId, UserOps.systemPerson))
          _ <- broadcastToAll(DiscussionActionConfirmedMessage(result))
        yield ()
      }
      _ <- confirmedActionRepository.truncate
    yield topicIds.size

  /** List all active discussion topics for admin tooling.
    * Uses a DB reload to avoid stale in-memory state in admin APIs.
    */
  def listAllTopics: Task[List[AdminTopicInfo]] =
    import neotype.unwrap
    discussionStore.reloadFromDatabase.map { state =>
      state.data.values.toList
        .sortBy(_.createdAtEpochMs)
        .map(d =>
          AdminTopicInfo(
            id = d.id.unwrap,
            topic = d.topic.unwrap,
            facilitator = d.facilitator.unwrap,
            votes = d.votes,
          )
        )
    }

  /** Delete one topic as an admin operation and force state reconciliation.
    *
    * This path bypasses the discussion action pipeline so admin cleanup is not
    * blocked by tertiary concerns (event-log/slack failures).
    */
  def deleteTopicAsAdmin(topicId: TopicId): Task[Boolean] =
    import neotype.unwrap
    for
      _ <- discussionRepository.softDelete(topicId.unwrap)
      reloadedDiscussionState <- discussionStore.reloadFromDatabase
      _ <- broadcastToAll(SessionService.discussionStateReplace(reloadedDiscussionState))
      _ <- slackNotifier
        .notifyDiscussion(
          DiscussionActionConfirmed.Delete(topicId),
          msg => broadcastToAll(DiscussionActionConfirmedMessage(msg)),
        )
        .catchAll(err => ZIO.logError(s"Admin delete Slack cleanup failed (non-fatal) for topic ${topicId.unwrap}: $err"))
        .ignore
    yield !reloadedDiscussionState.data.contains(topicId)

  /** Delete all records attributed to users in RandomUsers.pool.
    *
    * Strategy:
    * 1) Delete confirmed_actions rows for these actors (no FK to users)
    * 2) Delete users; FK cascades remove dependent rows
    * 3) Reload/broadcast all entity states to keep clients synchronized
    */
  def deleteAllRandomUserRecords: Task[DeleteRandomUsersResult] =
    import neotype.unwrap
    val usernames = RandomUsers.pool.map(_.unwrap).distinct
    for
      deletedConfirmedActions <- confirmedActionRepository.deleteByActors(usernames)
      deletedUsers <- userRepository.deleteByUsernames(usernames)
      _ <- reloadAllStateFromDatabase
    yield DeleteRandomUsersResult(
      deletedUsers = deletedUsers,
      deletedConfirmedActions = deletedConfirmedActions,
    )

  /** Reload all entity state from the database and broadcast full replacements.
    *
    * Useful when data was modified out-of-band (e.g. direct SQL edits) and
    * in-memory state needs to be reconciled without restarting the server.
    * [[catchUp]] does it by itself, for what has changed.
    */
  def reloadAllStateFromDatabase: Task[ReloadStateResult] =
    for
      reloadedDiscussionState <- discussionStore.reloadFromDatabase
      reloadedLightningState <- lightningTalkService.reloadFromDatabase
      reloadedHackathonState <- hackathonProjectService.reloadFromDatabase
      reloadedActivityState <- activityService.reloadFromDatabase
      _ <- ZIO.foreachDiscard(
        SessionService.entityStateReplaces(
          reloadedDiscussionState,
          reloadedLightningState,
          reloadedHackathonState,
          reloadedActivityState,
        ),
      )(broadcastToAll)
    yield ReloadStateResult(
      discussions = reloadedDiscussionState.data.size,
      lightningTalks = reloadedLightningState.proposals.size,
      hackathonProjects = reloadedHackathonState.projects.size,
      activities = reloadedActivityState.activities.size,
    )

  /** Loads whatever the Blood version, or anyone else, has changed in the database, and tells every open page. */
  def catchUp: Task[Unit] =
    telling.withPermit(
      for
        versions    <- board.versions
        discussions <- discussionStore.catchUp(versions)
        talks       <- lightningTalkService.catchUp(versions)
        projects    <- hackathonProjectService.catchUp(versions)
        activities  <- activityService.catchUp(versions)
        changed      = discussions.map(SessionService.discussionStateReplace) ++ talks.map(SessionService.lightningStateReplace) ++
                         projects.map(SessionService.hackathonStateReplace) ++ activities.map(SessionService.activityStateReplace)
        _           <- ZIO.foreachDiscard(changed)(tellAll)
      yield ()
    )

  /** [[catchUp]] for something that can go on with what's in memory. */
  def catchUpIfPossible: UIO[Unit] =
    catchUp.catchAllCause(cause =>
      ZIO.logErrorCause("Couldn't look for changes made elsewhere", cause) @@ ZIOAspect.annotated("stage", "openspaces-catch-up"))

  /** Looks for changes made elsewhere while a page is open. With none it leaves the database alone, so that can sleep;
    * opening one, an agent's request and the scheduler each look first.
    */
  def startCatchingUp(interval: Duration = 3.seconds): UIO[Fiber.Runtime[Nothing, Unit]] =
    (ZIO.sleep(interval) *>
      channelRegistry.get.flatMap(reg => catchUpIfPossible.when(reg.connected.nonEmpty))).forever.fork

  private def scheduleMessage(message: WebSocketMessageFromServer): Boolean = message match
    case _: DiscussionActionConfirmedMessage | _: ActivityActionConfirmedMessage | _: LightningTalkActionConfirmedMessage => true
    case _ => false

  private def handleTicket(
    ticket: Ticket,
    channel: OpenSpacesServerChannel,
  ): ZIO[Any, Throwable, Unit] =
    defer:
      val grant = authenticatedTicketService
        .use(ticket)
        .mapError(new Exception(_))
        .run
      channelRegistry
        .update(reg =>
          reg.copy(pending = reg.pending.updated(channel, Vector.empty)),
        )
        .run
      catchUpIfPossible.run
      val locationState = locationService.snapshot.run
      val initialMessages =
        SessionService.entityStateReplaces(
          discussionStore.snapshot.run,
          lightningTalkService.snapshot.run,
          hackathonProjectService.snapshot.run,
          activityService.snapshot.run,
        ) ++ Vector(
          LocationActionConfirmedMessage(
            LocationActionConfirmed.StateReplace(locationState.locations.values.toList),
          ),
          SlackReplyCountsMessage(slackReplyCounts.get.run),
        )
      val messagesToSend = channelRegistry
        .modify(reg =>
          val queued = reg.pending.getOrElse(channel, Vector.empty)
          (
            // Send the authoritative snapshots last so any queued stale deltas
            // (for example after out-of-band DB edits followed by a reload)
            // cannot override the fresh state on newly authenticated clients.
            (queued ++ initialMessages).filter(m => !grant.scheduleOnly || scheduleMessage(m)),
            reg.copy(
              connected = reg.connected + (channel -> Option.unless(grant.scheduleOnly)(grant)),
              pending = reg.pending - channel,
            ),
          )
        )
        .run
      ZIO.foreachDiscard(messagesToSend)(message =>
        channel
          .send(message)
          .tapError(_ =>
            channelRegistry.update(reg =>
              reg.copy(
                connected = reg.connected - channel,
                pending = reg.pending - channel,
              ),
            ),
          )
          .ignore,
      ).run

  private def broadcastToAll(message: WebSocketMessageFromServer): Task[Unit] =
    telling.withPermit(tellAll(message))

  /** Sends it, or gives up on a connection that isn't taking anything: its page opens another when it stops hearing the beat. */
  private def sendOrDrop(channel: OpenSpacesServerChannel, message: WebSocketMessageFromServer): UIO[Unit] =
    channel.send(message).ignore.timeout(2.seconds).flatMap {
      case Some(_) => ZIO.unit
      case None    =>
        ZIO.logWarning("Dropped a connection that stopped taking messages") @@ ZIOAspect.annotated("stage", "openspaces-send") *>
          channelRegistry.update(reg => reg.copy(connected = reg.connected - channel, pending = reg.pending - channel))
    }

  /** For whoever has `telling`. */
  private def tellAll(message: WebSocketMessageFromServer): Task[Unit] =
    defer:
      // Persist to confirmed_actions log (fire-and-forget, skip Rejected/Unauthorized/StateReplace)
      persistIfLoggable(message).ignore.run

      // Each service keeps its own state as it applies an action or loads it. Only what doesn't go through one is
      // applied here: a change made elsewhere may have been loaded since, which applying an action again would undo.
      message match
        case DiscussionActionConfirmedMessage(linked: DiscussionActionConfirmed.SlackThreadLinked) =>
          discussionStore.applyConfirmed(linked).run
        case LightningTalkActionConfirmedMessage(linked: LightningTalkActionConfirmed.SlackThreadLinked) =>
          lightningTalkService.applyConfirmed(linked).run
        case HackathonProjectActionConfirmedMessage(linked: HackathonProjectActionConfirmed.SlackThreadLinked) =>
          hackathonProjectService.applyConfirmed(linked).run
        case ActivityActionConfirmedMessage(linked: ActivityActionConfirmed.SlackThreadLinked) =>
          activityService.applyConfirmed(linked).run
        case LocationActionConfirmedMessage(locationConfirmed) =>
          locationService.applyConfirmed(locationConfirmed).run
        case SlackReplyCountsMessage(counts) =>
          slackReplyCounts.set(counts).run
        case _ =>
          ZIO.unit.run
      updates.publish(message).run
      val registryBeforeBroadcast = channelRegistry.get.run
      message match
        case SlackReplyCountsMessage(_) =>
          ZIO.logInfo(
            s"Broadcasting SlackReplyCountsMessage to connected=${registryBeforeBroadcast.connected.size}, pending=${registryBeforeBroadcast.pending.size}"
          ).run
        case _ =>
          ZIO.unit.run
      val channels = channelRegistry
        .modify(reg =>
          val updatedPending =
            reg.pending.view.mapValues(buffer => buffer :+ message).toMap
          (
            reg.connected.collect { case (ch, actor) if actor.nonEmpty || scheduleMessage(message) => ch }.toSet,
            reg.copy(pending = updatedPending),
          )
        )
        .run
      ZIO.foreachParDiscard(channels)(sendOrDrop(_, message)).run

  /** Persist state-changing actions to the confirmed_actions log. */
  private def persistIfLoggable(message: WebSocketMessageFromServer): Task[Unit] =
    import neotype.unwrap

    def persistAction[A <: HasActor & Product: zio.json.JsonEncoder](
      entityType: String,
      action: A,
    ): Task[Unit] =
      ZIO.when(action.isStateChange)(
        confirmedActionRepository.append(entityType, action.productPrefix, action.toJson, action.actor.map(_.unwrap)),
      ).unit

    message match
      case DiscussionActionConfirmedMessage(action)       => persistAction("Discussion", action)
      case LightningTalkActionConfirmedMessage(action)    => persistAction("LightningTalk", action)
      case HackathonProjectActionConfirmedMessage(action) => persistAction("HackathonProject", action)
      case ActivityActionConfirmedMessage(action)         => persistAction("Activity", action)
      case LocationActionConfirmedMessage(action)         => persistAction("Location", action)
      case _                                              => ZIO.unit

  def removeChannel(channel: OpenSpacesServerChannel): Task[Unit] =
    for
      // Check if this channel had an associated user sharing location
      userOpt <- channelToUser.modify(m => (m.get(channel), m - channel))
      // If user was sharing, broadcast that they stopped
      _ <- userOpt match
        case Some(person) =>
          locationService.removeUser(person).flatMap {
            case Some(confirmed) => broadcastToAll(LocationActionConfirmedMessage(confirmed))
            case None => ZIO.unit
          }
        case None => ZIO.unit
      _ <- channelRegistry.update(reg =>
        reg.copy(
          connected = reg.connected - channel,
          pending = reg.pending - channel,
        ),
      )
    yield ()

  // ---- Acting for someone who isn't on a WebSocket (the MCP server) ----
  //
  // The same checks as the socket (see isAuthorizedFor) and the same apply/publish path, so
  // everyone's open app updates live and Slack hears about it. What's returned includes a
  // Rejected/Unauthorized result, which only the caller sees. What they may do is the request's
  // (RequestIdentity.access, which the MCP route sets from the gate's claims).

  def actFor(person: Person, action: DiscussionAction): Task[List[DiscussionActionConfirmed]] =
    actFor(discussions, person, action)

  def actFor(person: Person, action: ActivityAction): Task[List[ActivityActionConfirmed]] =
    actFor(activities, person, action)

  def actFor(person: Person, action: LightningTalkAction): Task[List[LightningTalkActionConfirmed]] =
    actFor(lightningTalks, person, action)

  def actFor(person: Person, action: HackathonProjectAction): Task[List[HackathonProjectActionConfirmed]] =
    actFor(hackathonProjects, person, action)

  /** Share or stop sharing `person`'s location. Only their own; false if not allowed. */
  def shareLocationFor(person: Person, action: LocationAction): Task[Boolean] =
    if action.actor != person then ZIO.succeed(false)
    else
      RequestIdentity.access.get.map(SessionService.isAuthorizedFor(_, action)).flatMap { ok =>
        ZIO.when(ok)(locationService.applyAction(action).flatMap(r => broadcastToAll(LocationActionConfirmedMessage(r)))).as(ok)
      }

  private def actFor[A <: ActorAction, C](entity: EntityChannel[A, C], person: Person, action: A): Task[List[C]] =
    (if action.actor == person then RequestIdentity.access.get.map(SessionService.isAuthorizedFor(_, action)) else ZIO.succeed(false)).flatMap { ok =>
      if ok then applyAndPublish(entity, action, None)
      else ZIO.succeed(List(entity.unauthorized(action)))
    }

  /** Apply an action and broadcast to all clients + Slack. Used by scheduler. */
  def applyAndBroadcast(action: DiscussionAction): Task[DiscussionActionConfirmed] =
    applyAndPublish(discussions, action, None).flatMap(results =>
      ZIO.fromOption(results.headOption).orElseFail(IllegalStateException("A discussion action gave no result")))

  private def handleLocationAction(
    channel: OpenSpacesServerChannel,
    locationAction: LocationAction,
  ): Task[Unit] =
    for
      // Track which user is on which channel for disconnect cleanup
      _ <- locationAction match
        case LocationAction.StartSharing(person, _, _, _) =>
          channelToUser.update(_ + (channel -> person))
        case LocationAction.StopSharing(person) =>
          channelToUser.update(_ - channel)
        case _ => ZIO.unit
      result <- locationService.applyAction(locationAction)
      _ <- broadcastToAll(LocationActionConfirmedMessage(result))
    yield ()

  /** Start background fiber to expire stale locations (every 10 minutes) */
  def startLocationExpirationCheck(interval: Duration = 10.minutes): Task[Fiber.Runtime[Throwable, Unit]] =
    val checkLoop =
      (for
        expired <- locationService.expireStaleLocations
        _ <- ZIO.foreachDiscard(expired)(confirmed =>
          broadcastToAll(LocationActionConfirmedMessage(confirmed))
        )
      yield ()).catchAll { error =>
        ZIO.logError(s"Error checking location expiration: ${error.getMessage}")
      }

    checkLoop.repeat(Schedule.fixed(interval)).unit.fork

  /** An action is authorized when:
    * - the channel authenticated with a ticket,
    * - the action's actor is the user that ticket was issued for (no acting on behalf of others),
    * - their ticket says central sign-in granted them OpenSpaces (or they're an admin), and
    * - admin-only actions come from an admin.
    *
    * Ownership rules (e.g. only a facilitator may rename their topic) live in the
    * entity services, which know the current owners.
    */
  private def isTicketedActionAuthorized(
    channel: OpenSpacesServerChannel,
    action: ActorAction,
  ): Task[Boolean] =
    import neotype.unwrap
    channelRegistry.get.map(_.connected.get(channel).flatten).flatMap {
      case Some(grant) if grant.owner == action.actor => ZIO.succeed(SessionService.isAuthorizedFor(grant.access, action))
      case _                                          => ZIO.succeed(false)
    }

  /** Start the background Slack reply count refresh.
    * Periodically fetches reply counts for all threads and broadcasts to clients.
    */
  def startSlackReplyCountRefresh(interval: Duration = 3.minutes): Task[Fiber.Runtime[Throwable, Unit]] =
    val refreshLoop =
      (for
        startedAt <- Clock.nanoTime
        _ <- ZIO.logInfo("Fetching Slack reply counts...")
        counts <- slackNotifier.fetchReplyCounts
        _ <- slackReplyCounts.set(counts)
        total =
          counts.discussions.size +
            counts.lightningTalks.size +
            counts.hackathonProjects.size +
            counts.activities.size
        totalReplies =
          counts.discussions.values.sum +
            counts.lightningTalks.values.sum +
            counts.hackathonProjects.values.sum +
            counts.activities.values.sum
        _ <- ZIO.when(total > 0)(
          ZIO.logInfo(s"Broadcasting reply counts for $total threads (total replies: $totalReplies)") *>
            broadcastToAll(SlackReplyCountsMessage(counts))
        )
        finishedAt <- Clock.nanoTime
        elapsedSeconds = (finishedAt - startedAt) / 1000000000L
        _ <- ZIO.logInfo(s"Slack reply count refresh cycle completed in ${elapsedSeconds}s")
      yield ()).catchAll { error =>
        ZIO.logError(s"Error fetching Slack reply counts: ${error.getMessage}")
      }

    refreshLoop.repeat(Schedule.fixed(interval)).unit.fork

  /** The beat every open page listens for (platform/client's `Heartbeat`): one that stops hearing it
    * replaces its connection. It also keeps proxies from closing idle sockets.
    */
  def startWebSocketKeepAlive(interval: Duration = com.billding.platform.hosting.LiveUpdates.BeatEvery): Task[Fiber.Runtime[Throwable, Unit]] =
    (ZIO.sleep(interval) *>
      channelRegistry.get.flatMap(reg =>
        ZIO.foreachParDiscard(reg.connected.keys)(channel =>
          channel.send(KeepAliveMessage).ignore,
        ),
      )).forever
      .fork

object SessionService:
  /** Taking part needs a central grant; running the event (deleting, locking, drawing talks)
    * needs a site admin.
    */
  def isAuthorizedFor(access: Access, action: ActorAction): Boolean =
    access.admin || (access.granted && !requiresAdmin(action))

  private def requiresAdmin(action: ActorAction): Boolean =
    action match
      case _: DiscussionAction.Delete              => true
      case _: DiscussionAction.SetLockedTimeslot   => true
      case _: LightningTalkAction.SetAssignment    => true
      case _: LightningTalkAction.DrawForNextNight => true
      case _                                       => false

  def discussionStateReplace(state: DiscussionState): WebSocketMessageFromServer =
    DiscussionActionConfirmedMessage(
      DiscussionActionConfirmed.StateReplace(state.data.values.toList, state.slots),
    )

  def lightningStateReplace(state: LightningTalkState): WebSocketMessageFromServer =
    LightningTalkActionConfirmedMessage(LightningTalkActionConfirmed.StateReplace(state.proposals.values.toList))

  def hackathonStateReplace(state: HackathonProjectState): WebSocketMessageFromServer =
    HackathonProjectActionConfirmedMessage(HackathonProjectActionConfirmed.StateReplace(state.projects.values.toList))

  def activityStateReplace(state: ActivityState): WebSocketMessageFromServer =
    ActivityActionConfirmedMessage(ActivityActionConfirmed.StateReplace(state.activities.values.toList))

  /** Full-state replacements for every persisted entity type. */
  def entityStateReplaces(
    discussions: DiscussionState,
    lightningTalks: LightningTalkState,
    hackathonProjects: HackathonProjectState,
    activities: ActivityState,
  ): Vector[WebSocketMessageFromServer] =
    Vector(
      discussionStateReplace(discussions),
      lightningStateReplace(lightningTalks),
      hackathonStateReplace(hackathonProjects),
      activityStateReplace(activities),
    )

  val layer =
    ZLayer.fromZIO:
      defer:
        SessionService(
          Ref.make(
            ChannelRegistry(
              connected = Map.empty,
              pending = Map.empty,
            ),
          ).run,
          Ref.make(
            SlackReplyCounts(
              discussions = Map.empty,
              lightningTalks = Map.empty,
              hackathonProjects = Map.empty,
              activities = Map.empty,
            ),
          ).run,
          ZIO.service[DiscussionStore].run,
          ZIO.service[LightningTalkService].run,
          ZIO.service[HackathonProjectService].run,
          ZIO.service[ActivityService].run,
          ZIO.service[LocationService].run,
          ZIO.service[AuthenticatedTicketService].run,
          ZIO.service[SlackNotifier].run,
          ZIO.service[ConfirmedActionRepository].run,
          ZIO.service[UserRepository].run,
          ZIO.service[DiscussionRepository].run,
          Ref.make(Map.empty[OpenSpacesServerChannel, Person]).run,
          // Sliding: a slow follower drops old updates rather than slowing broadcasts.
          Hub.sliding[WebSocketMessageFromServer](256).run,
          ZIO.service[Board].run,
          Semaphore.make(1).run,
        )
