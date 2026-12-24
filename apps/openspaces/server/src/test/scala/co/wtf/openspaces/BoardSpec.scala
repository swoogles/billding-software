package co.wtf.openspaces

import co.wtf.openspaces.activities.*
import co.wtf.openspaces.auth.{AuthenticatedTicketService, Profiles}
import co.wtf.openspaces.db.*
import co.wtf.openspaces.discussions.*
import co.wtf.openspaces.hackathon.*
import co.wtf.openspaces.lighting_talks.*
import co.wtf.openspaces.lightning_talks.LightningTalkService
import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.test.*

import javax.sql.DataSource

/** The event is changed by the Blood version too, in the same database. Here a second server, or plain SQL as Blood
  * sends it, stands in for that one.
  */
object BoardSpec extends ZIOSpecDefault:
  private type Server = SessionService & DiscussionStore & LightningTalkService & HackathonProjectService & ActivityService & Board

  /** A server of its own, as OpenSpacesApp makes it, but without Slack. */
  private def server(ds: DataSource): ZIO[Scope, Throwable, ZEnvironment[Server]] =
    ZLayer.make[Server](
      ZLayer.succeed(ds),
      Board.layer, UserRepository.layer, RoomRepository.layer, TimeSlotRepository.layer, Profiles.layer, EventRepository.layer,
      DiscussionRepository.layer, TopicVoteRepository.layer, LightningTalkRepository.layer, HackathonProjectRepository.layer,
      HackathonProjectMemberRepository.layer, ActivityRepository.layer, ActivityInterestRepository.layer, ActivityDismissalRepository.layer,
      ConfirmedActionRepository.layer, GlyphiconService.layer, PersistentDiscussionStore.layer, LightningTalkService.layer,
      HackathonProjectService.layer, ActivityService.layer, TestLayers.locationServiceLayer, AuthenticatedTicketService.layer,
      TestLayers.slackNotifierLayer, SessionService.layer,
    ).build

  /** As Blood does it: every table named with its schema, and no search_path. */
  private def elsewhere(ds: DataSource)(sql: String*): Task[Unit] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try
        val s = c.createStatement()
        s.execute("SET search_path TO ''")
        sql.foreach(s.execute)
        s.execute("SET search_path TO openspaces")
      finally c.close()
    }.unit

  private def two = TestDatabase.pool("openspaces").flatMap(ds => server(ds).zip(server(ds)).map((a, b) => (ds, a, b)))

  private val ana = Person("ana")
  private def topic(s: String) = Topic.unsafeMake(s)

  /** What the pages open on `on` are told while `work` runs. */
  private def told(on: ZEnvironment[Server])(work: Task[Any]): Task[Chunk[WebSocketMessageFromServer]] =
    ZIO.scoped(
      for
        heard <- Ref.make(Chunk.empty[WebSocketMessageFromServer])
        _     <- on.get[SessionService].serverUpdates.tap(m => heard.update(_ :+ m)).runDrain.forkScoped
        _     <- ZIO.sleep(100.millis)
        _     <- work
        _     <- ZIO.sleep(100.millis)
        all   <- heard.get
      yield all
    )

  def spec = suite("Two versions, one event")(
    test("every part one changes, the other hears of once, and never of its own") {
      two.flatMap { (_, a, b) =>
        val here = b.get[SessionService]
        for
          added <- a.get[DiscussionStore].applyAction(DiscussionAction.Add(topic("Shared"), ana))
          _     <- a.get[LightningTalkService].applyAction(LightningTalkAction.SetParticipation(ana, true))
          _     <- a.get[HackathonProjectService].applyAction(HackathonProjectAction.Create(ProjectTitle.unsafeMake("A project"), ana))
          window <- a.get[ActivityService].allowedEventWindow.someOrFailException
          _     <- a.get[ActivityService].applyAction(ActivityAction.Create(ActivityDescription.unsafeMake("A hike"), window._1.plusDays(4), ana))
          first <- told(b)(here.catchUp)
          again <- told(b)(here.catchUp)
          own   <- told(a)(a.get[SessionService].catchUp)
          topics     <- b.get[DiscussionStore].snapshot
          talks      <- b.get[LightningTalkService].snapshot
          projects   <- b.get[HackathonProjectService].snapshot
          activities <- b.get[ActivityService].snapshot
        yield assertTrue(first.size == 4, again.isEmpty, own.isEmpty, topics.data.values.map(_.topic).toList == List(topic("Shared")),
          talks.proposals.size == 1, projects.projects.size == 1, activities.activities.size == 1)
      }
    },
    test("only one can have a room at a time, however close they are") {
      two.flatMap { (_, a, b) =>
        for
          state   <- a.get[DiscussionStore].snapshot
          slots    = state.slots.flatMap(_.slots).flatMap(s => s.rooms.map(RoomSlot(_, s.time))).take(6)
          tries    = for (slot, i) <- slots.zipWithIndex; (server, name) <- List(a -> "a", b -> "b"); n <- 1 to 2
                     yield server.get[DiscussionStore].applyAction(DiscussionAction.AddWithRoomSlot(topic(s"Topic $name $i $n"), Person(s"$name$i$n"), slot))
          results <- ZIO.collectAllPar(tries)
          _       <- a.get[SessionService].catchUp *> b.get[SessionService].catchUp
          left    <- a.get[DiscussionStore].snapshot
          right   <- b.get[DiscussionStore].snapshot
          taken    = left.data.values.flatMap(_.roomSlot).toList
        yield assertTrue(slots.size == 6, results.count(_.isInstanceOf[DiscussionActionConfirmed.AddResult]) == 6,
          taken.size == 6, taken.toSet == slots.toSet, left.data.keySet == right.data.keySet)
      }
    },
    test("a move is refused if it was moved elsewhere first, though no page has been told yet") {
      two.flatMap { (ds, a, b) =>
        for
          state <- a.get[DiscussionStore].snapshot
          slots  = state.slots.flatMap(_.slots).flatMap(s => s.rooms.map(RoomSlot(_, s.time))).take(2)
          made  <- a.get[DiscussionStore].applyAction(DiscussionAction.AddWithRoomSlot(topic("Moves"), ana, slots(0)))
          id     = made match { case DiscussionActionConfirmed.AddResult(d) => d.id; case other => throw IllegalStateException(s"$other") }
          _     <- b.get[SessionService].catchUp
          _     <- elsewhere(ds)("UPDATE openspaces.discussions SET room_id = NULL, time_slot_id = NULL")
          move   = DiscussionAction.SetRoomSlot(id, Some(slots(0)), Some(slots(1)), ana)
          moved <- b.get[DiscussionStore].applyAction(move)
          after <- b.get[DiscussionStore].snapshot
          heard <- told(b)(b.get[SessionService].catchUp)
        yield assertTrue(moved == DiscussionActionConfirmed.Rejected(move), after.data(id).roomSlot.isEmpty, heard.size == 1)
      }
    },
    test("a vote, a new room and a deleted person are all noticed") {
      two.flatMap { (ds, a, _) =>
        val here = a.get[SessionService]
        def notices(sql: String*) = told(a)(elsewhere(ds)(sql*) *> here.catchUp).map(_.size)
        for
          _       <- a.get[DiscussionStore].applyAction(DiscussionAction.Add(topic("Voted for"), ana))
          vote    <- notices("INSERT INTO openspaces.users (github_username) VALUES ('bo')",
                       "INSERT INTO openspaces.topic_votes (topic_id, github_username, position) SELECT id, 'bo', 'Interested' FROM openspaces.discussions")
          votes   <- a.get[DiscussionStore].snapshot.map(_.data.values.map(_.votes).sum)
          room    <- notices("INSERT INTO openspaces.rooms (name, capacity) VALUES ('Attic', 4)",
                       "INSERT INTO openspaces.time_slots (room_id, start_time, end_time) SELECT id, '2030-01-01 09:00', '2030-01-01 10:00' FROM openspaces.rooms WHERE name = 'Attic'")
          person  <- notices("DELETE FROM openspaces.users WHERE github_username = 'ana'")
          topics  <- a.get[DiscussionStore].snapshot.map(_.data.size)
          nothing <- notices("UPDATE openspaces.users SET display_name = 'Bo'")
        yield assertTrue(vote == 1, votes == 2, room == 1, person == 1, topics == 0, nothing == 0)
      }
    },
    test("an action that can't have the lock fails in seconds, and the next one works") {
      two.flatMap { (ds, a, _) =>
        val add = a.get[DiscussionStore].applyAction(DiscussionAction.Add(topic("Waits"), ana))
        ZIO.scoped(
          ZIO.acquireRelease(ZIO.attemptBlocking {
            val c = ds.getConnection; c.setAutoCommit(false)
            c.createStatement().execute("SELECT pg_advisory_xact_lock(hashtext('openspaces board'))"); c
          })(c => ZIO.attemptBlocking { c.rollback(); c.setAutoCommit(true); c.close() }.orDie) *> add.timed.either
        ).zip(add).map((blocked, then_) => assertTrue(blocked.isLeft, then_.isInstanceOf[DiscussionActionConfirmed.AddResult]))
      }
    },
  ) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.sequential @@ TestAspect.timeout(60.seconds)
