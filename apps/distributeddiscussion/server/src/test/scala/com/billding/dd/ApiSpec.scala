package com.billding.dd

import com.billding.dd.audio.*
import com.billding.dd.db.*
import com.billding.dd.stick.*
import com.billding.platform.hosting.{FileStore, SignedInUser}
import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.nio.file.Files
import java.util.UUID

/** The API as the gate hands it requests: identity from SignedInUser headers only. */
object ApiSpec extends ZIOSpecDefault:

  /** Clean-up that only halves the duration, so these tests don't need ffmpeg (EpisodeSpec does). */
  private def fakeEpisodes(segments: SegmentRepo): EpisodeService = new EpisodeService:
    def process(segment: UUID) = segments.settle(segment, "ready", 5) *> segments.find(segment)
    def catchUp                = ZIO.unit

  private def world = worldAndDb.map(_._1)

  /** The app over a throwaway database and a folder. */
  private val worldAndDb =
    for
      ds       <- TestDatabase.pool(DistributedDiscussionApp.Schema)
      live     <- com.billding.platform.hosting.LiveUpdates.make[UUID, Changed]
      audioDir <- ZIO.attemptBlocking(Files.createTempDirectory("dd-audio"))
      segments  = SegmentRepoLive(ds)
    yield (Api.routes.provideEnvironment(
      ZEnvironment[ParticipantRepo](ParticipantRepoLive(ds)) ++ ZEnvironment[DiscussionRepo](DiscussionRepoLive(ds)) ++
        ZEnvironment[DiscussionParticipantRepo](DiscussionParticipantRepoLive(ds)) ++ ZEnvironment[SegmentRepo](segments) ++
        ZEnvironment[InviteLinkRepo](InviteLinkRepoLive(ds)) ++ ZEnvironment[FileStore](FileStore.folder(audioDir)) ++
        ZEnvironment(TalkingStick(ds)) ++ ZEnvironment(fakeEpisodes(segments)) ++ ZEnvironment(live)
    ), DiscussionRepoLive(ds))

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
        str(me, "displayName") == "Ann",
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
        _               <- db.updateStatus(UUID.fromString(id), "closed")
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
  ) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore) @@ TestAspect.withLiveClock
