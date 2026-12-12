package com.billding.dd

import com.billding.dd.audio.*
import com.billding.dd.db.*
import com.billding.dd.stick.*
import com.billding.dd.storage.*
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.UUID

/** The API as the gate hands it requests: identity from SignedInUser headers only. */
object ApiSpec extends ZIOSpecDefault:

  // ---- In-memory stand-ins for the Postgres repositories ----

  final class Db(
    participants: Ref[Map[UUID, ParticipantRow]],
    discussions: Ref[Map[UUID, DiscussionRow]],
    members: Ref[Set[(UUID, UUID)]],
    segments: Ref[List[SegmentRow]],
    invites: Ref[List[InviteLinkRow]],
  ):
    val participantRepo: ParticipantRepo = new ParticipantRepo:
      def findById(id: UUID) = participants.get.map(_.get(id))
      def findByEmail(email: String) = participants.get.map(_.values.find(_.email == email))
      def findOrCreate(email: String, displayName: String) =
        participants.modify { ps =>
          ps.values.find(_.email == email) match
            case Some(p) => (p, ps)
            case None =>
              val p = ParticipantRow(UUID.randomUUID(), email, Some(displayName), Instant.EPOCH)
              (p, ps.updated(p.id, p))
        }
      def create(row: ParticipantRow) = participants.update(_.updated(row.id, row))
      def updateDisplayName(id: UUID, displayName: String) =
        participants.update(ps => ps.get(id).fold(ps)(p => ps.updated(id, p.copy(displayName = Some(displayName)))))

    val discussionRepo: DiscussionRepo = new DiscussionRepo:
      def findById(id: UUID) = discussions.get.map(_.get(id))
      def findByParticipant(participantId: UUID) =
        members.get.zip(discussions.get).map((ms, ds) => ds.values.filter(d => ms.contains((d.id, participantId))).toList)
      def create(row: DiscussionRow) = discussions.update(_.updated(row.id, row))
      def updateStatus(id: UUID, status: String) =
        discussions.update(ds => ds.get(id).fold(ds)(d => ds.updated(id, d.copy(status = status))))

    val memberRepo: DiscussionParticipantRepo = new DiscussionParticipantRepo:
      def isParticipant(discussionId: UUID, participantId: UUID) = members.get.map(_.contains((discussionId, participantId)))
      def addParticipant(discussionId: UUID, participantId: UUID) = members.update(_ + ((discussionId, participantId)))
      def getParticipants(discussionId: UUID) = members.get.map(_.collect { case (`discussionId`, p) => p }.toList)
      def getParticipantCount(discussionId: UUID) = getParticipants(discussionId).map(_.size)

    val segmentRepo: SegmentRepo = new SegmentRepo:
      def findByDiscussion(discussionId: UUID) = segments.get.map(_.filter(_.discussionId == discussionId))
      def create(row: SegmentRow) = segments.update(_ :+ row)
      def updateDuration(id: UUID, durationSeconds: Double) =
        segments.update(_.map(s => if s.id == id then s.copy(durationSeconds = durationSeconds) else s))
      def totalDuration(discussionId: UUID) = findByDiscussion(discussionId).map(_.map(_.durationSeconds).sum)

    val inviteRepo: InviteLinkRepo = new InviteLinkRepo:
      def findByToken(token: String) = invites.get.map(_.find(_.token == token))
      def findByDiscussion(discussionId: UUID) = invites.get.map(_.filter(_.discussionId == discussionId))
      def create(row: InviteLinkRow) = invites.update(_ :+ row)

  /** Processing that only halves the duration, so the tests don't need ffmpeg. */
  private val fakeEpisodes: EpisodeService = new EpisodeService:
    def processNewSegment(discussionId: UUID, segmentId: UUID, rawData: Array[Byte]) =
      ZIO.succeed(ProcessedSegment(segmentId, Path.of("raw"), Path.of("processed"), 10, 5))
    def getEpisodeDraft(discussionId: UUID)                     = ZIO.none
    def getProcessedSegment(discussionId: UUID, segmentId: UUID) = ZIO.none
    def rebuildEpisodeDraft(discussionId: UUID)                 = ZIO.none

  private def world = worldAndDb.map(_._1)

  private def worldAndDb =
    for
      db       <- (Ref.make(Map.empty[UUID, ParticipantRow]) <*> Ref.make(Map.empty[UUID, DiscussionRow]) <*> Ref.make(Set.empty[(UUID, UUID)])
                    <*> Ref.make(List.empty[SegmentRow]) <*> Ref.make(List.empty[InviteLinkRow])).map(Db(_, _, _, _, _))
      stick    <- TalkingStick.inMemory
      live     <- com.billding.platform.hosting.LiveUpdates.make[UUID, Api.Changed]
      audioDir <- ZIO.attemptBlocking(Files.createTempDirectory("dd-audio"))
    yield (Api.routes.provideEnvironment(
      ZEnvironment(db.participantRepo, db.discussionRepo, db.memberRepo, db.segmentRepo, db.inviteRepo)
        ++ ZEnvironment[AudioStorage](LocalAudioStorage(audioDir)) ++ ZEnvironment(stick) ++ ZEnvironment(fakeEpisodes) ++ ZEnvironment(live)
    ), db)

  // ---- Requests as the gate would pass them ----

  private val Host = "http://discuss.localhost:8080"
  private val Bill = "bill@example.com" // holds a grant
  private val Ann  = "ann@example.com"  // signed in, no grant
  private val Eve  = "eve@example.com"  // signed in, never invited

  private def as(email: String, request: Request, granted: Boolean = false) = SignedInUser.claim(request, email, None, granted)
  private def url(path: String)                                             = URL.decode(s"$Host$path").toOption.get
  private def get(email: String, path: String)                              = as(email, Request.get(url(path)))
  private def post(email: String, path: String, body: String = "", granted: Boolean = false) =
    as(email, Request.post(url(path), Body.fromString(body)), granted)

  private def json(response: Response) = response.body.asString.map(_.fromJson[Json].toOption.get)
  private def field(j: Json, name: String) = j.asObject.flatMap(_.get(name))
  private def str(j: Json, name: String)   = field(j, name).flatMap(_.asString).getOrElse("")

  private def run(routes: Routes[Any, Response], request: Request) = ZIO.scoped(routes.runZIO(request))

  /** Bill starts a discussion and returns its id. */
  private def started(routes: Routes[Any, Response]) =
    run(routes, post(Bill, "/api/discussions", """{"topic":"Weekend plans"}""", granted = true)).flatMap(json).map(str(_, "id"))

  /** Bill invites, Ann opens the link: returns the discussion id and the redirect Ann got. */
  private def annJoins(routes: Routes[Any, Response]) =
    for
      id     <- started(routes)
      invite <- run(routes, post(Bill, s"/api/discussions/$id/invite")).flatMap(json)
      joined <- run(routes, get(Ann, str(invite, "shareUrl")))
    yield (id, invite, joined)

  def spec = suite("DistributedDiscussion API")(
    test("only people with a grant start discussions") {
      for
        routes  <- world
        refused <- run(routes, post(Ann, "/api/discussions", """{"topic":"Mine"}"""))
        created <- run(routes, post(Bill, "/api/discussions", """{"topic":"Weekend plans"}""", granted = true))
        me      <- run(routes, get(Ann, "/api/me")).flatMap(json)
      yield assertTrue(
        refused.status == Status.Forbidden,
        created.status == Status.Ok,
        field(me, "canCreate").contains(Json.Bool(false)),
        str(me, "displayName") == "ann",
      )
    },
    test("an invite link adds whoever opens it, and keeps working for the next person") {
      for
        routes              <- world
        (id, invite, joined) <- annJoins(routes)
        eveJoins            <- run(routes, get(Eve, str(invite, "shareUrl")))
        annSees             <- run(routes, get(Ann, s"/api/discussions/$id")).flatMap(json)
        list                <- run(routes, get(Ann, "/api/discussions")).flatMap(json)
      yield assertTrue(
        str(invite, "shareUrl").startsWith("/join/"),
        joined.status.isRedirection,
        joined.header(Header.Location).map(_.url.encode).contains(s"/discussion/$id"),
        eveJoins.status.isRedirection,
        str(annSees, "topic") == "Weekend plans",
        field(list, "discussions").flatMap(_.asArray).map(_.size).contains(1),
      )
    },
    test("people who weren't invited can't see or touch a discussion, or hear it") {
      for
        routes  <- world
        id      <- started(routes)
        details <- run(routes, get(Eve, s"/api/discussions/$id"))
        segs    <- run(routes, get(Eve, s"/api/discussions/$id/segments"))
        claim   <- run(routes, post(Eve, s"/api/discussions/$id/stick/claim"))
        invite  <- run(routes, post(Eve, s"/api/discussions/$id/invite"))
        audio   <- run(routes, get(Eve, s"/audio/$id/anything.webm"))
        draft   <- run(routes, get(Eve, s"/api/discussions/$id/episode-draft"))
        nobody  <- run(routes, Request.get(url(s"/api/discussions/$id")))
      yield assertTrue(
        List(details, segs, claim, invite, audio, draft).forall(_.status == Status.Forbidden),
        nobody.status == Status.Unauthorized,
      )
    },
    test("an unknown or closed discussion's invite link explains itself") {
      for
        (routes, db)    <- worldAndDb
        unknown         <- run(routes, get(Ann, "/join/not-a-token"))
        (id, invite, _) <- annJoins(routes)
        _               <- db.discussionRepo.updateStatus(UUID.fromString(id), "closed")
        late            <- run(routes, get(Eve, str(invite, "shareUrl")))
        eveIn           <- run(routes, get(Eve, s"/api/discussions/$id"))
      yield assertTrue(unknown.status == Status.NotFound, late.status == Status.Gone, eveIn.status == Status.Forbidden)
    },
    test("the stick knows who holds it: the other person sees it taken") {
      for
        routes       <- world
        (id, _, _)   <- annJoins(routes)
        billClaims   <- run(routes, post(Bill, s"/api/discussions/$id/stick/claim")).flatMap(json)
        annClaims    <- run(routes, post(Ann, s"/api/discussions/$id/stick/claim"))
        annSees      <- run(routes, get(Ann, s"/api/discussions/$id/stick")).flatMap(json)
        billId       <- run(routes, get(Bill, "/api/me")).flatMap(json).map(str(_, "id"))
        annStarts    <- run(routes, post(Ann, s"/api/discussions/$id/stick/start"))
        billStarts   <- run(routes, post(Bill, s"/api/discussions/$id/stick/start"))
      yield assertTrue(
        field(billClaims, "claimed").contains(Json.Bool(true)),
        annClaims.status == Status.Conflict,
        str(annSees, "heldBy") == billId,
        annStarts.status == Status.BadRequest,
        billStarts.status == Status.Ok,
      )
    },
    test("an upload is the signed-in person's, frees the stick, and starts their cooldown") {
      val boundary = "----dd"
      val form =
        s"""--$boundary\r
           |Content-Disposition: form-data; name="audio"; filename="recording.webm"\r
           |Content-Type: audio/webm\r
           |\r
           |not really webm\r
           |--$boundary\r
           |Content-Disposition: form-data; name="duration"\r
           |\r
           |10\r
           |--$boundary\r
           |Content-Disposition: form-data; name="participantId"\r
           |\r
           |00000000-0000-0000-0000-000000000001\r
           |--$boundary--\r
           |""".stripMargin
      for
        routes     <- world
        (id, _, _) <- annJoins(routes)
        _          <- run(routes, post(Ann, s"/api/discussions/$id/stick/claim"))
        _          <- run(routes, post(Ann, s"/api/discussions/$id/stick/start"))
        upload     <- run(routes, post(Ann, s"/api/discussions/$id/segments", form)
                        .addHeader(Header.ContentType(MediaType.multipart.`form-data`, Some(Boundary(boundary)))))
        uploaded   <- upload.body.asString
        segs       <- run(routes, get(Bill, s"/api/discussions/$id/segments")).flatMap(json)
        audioUrl    = field(segs, "segments").flatMap(_.asArray).flatMap(_.headOption).map(str(_, "audioUrl")).getOrElse("")
        audio      <- run(routes, get(Bill, audioUrl)).flatMap(_.body.asString)
        stick      <- run(routes, get(Ann, s"/api/discussions/$id/stick")).flatMap(json)
        billFree   <- run(routes, get(Bill, s"/api/discussions/$id/stick")).flatMap(json)
      yield assertTrue(
        upload.status == Status.Ok,
        uploaded.contains("\"processedDuration\":5"),
        audio == "not really webm",
        field(stick, "cooldownSeconds").isDefined,
        field(billFree, "free").contains(Json.Bool(true)),
        field(billFree, "cooldownSeconds").isEmpty,
      )
    },
    test("audio keys can't reach outside the discussion's folder") {
      for
        routes     <- world
        (id, _, _) <- annJoins(routes)
        sneaky     <- run(routes, get(Ann, s"/audio/$id/..%2F..%2Fetc%2Fpasswd"))
      yield assertTrue(sneaky.status == Status.NotFound)
    },
  )
