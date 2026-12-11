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

import java.time.Instant
import java.util.UUID

/** DistributedDiscussion's pages and API. The host's gate has already signed everyone in: who is
  * asking comes from [[SignedInUser]], never from the request body or query.
  */
object Api:
  type Env = ParticipantRepo & DiscussionRepo & DiscussionParticipantRepo & SegmentRepo & InviteLinkRepo &
    AudioStorage & TalkingStick & EpisodeService

  /** Ends a request early with this response. */
  final case class Refused(response: Response) extends Exception(null, null, false, false)

  private def refuse(status: Status, error: String) =
    ZIO.fail(Refused(Response.json(Json.Obj("error" -> Json.Str(error)).toJson).status(status)))

  private def obj(fields: (String, Json)*): Response = Response.json(Json.Obj(fields*).toJson)

  // ---- Who is asking ----

  /** The participant behind this request, created on their first visit with a name from their
    * GitHub login or their email.
    */
  def me(request: Request): ZIO[ParticipantRepo, Throwable, ParticipantRow] =
    SignedInUser.email(request) match
      // The gate never lets an unsigned request through; this is only defence in depth.
      case None => refuse(Status.Unauthorized, "not signed in")
      case Some(email) =>
        ZIO.serviceWithZIO[ParticipantRepo](repo =>
          repo.findByEmail(email).someOrElseZIO(
            repo.findOrCreate(email, SignedInUser.githubLogin(request).getOrElse(email.takeWhile(_ != '@')))
          )
        )

  private def uuid(raw: String) =
    ZIO.fromOption(scala.util.Try(UUID.fromString(raw)).toOption).orElse(refuse(Status.NotFound, "no such discussion"))

  /** The caller, if they take part in the discussion; otherwise the request is refused. */
  def member(rawId: String, request: Request): ZIO[ParticipantRepo & DiscussionParticipantRepo, Throwable, (UUID, ParticipantRow)] =
    for
      id      <- uuid(rawId)
      caller  <- me(request)
      allowed <- ZIO.serviceWithZIO[DiscussionParticipantRepo](_.isParticipant(id, caller.id))
      _       <- refuse(Status.Forbidden, "not a participant in this discussion").unless(allowed)
    yield (id, caller)

  /** Runs a handler, turning refusals into their response and logging anything else. */
  private def handle[R](stage: String)(effect: ZIO[R, Throwable, Response]): ZIO[R, Nothing, Response] =
    effect.catchAll {
      case Refused(response) => ZIO.succeed(response)
      case e =>
        ZIO.logErrorCause(s"DistributedDiscussion request failed: ${e.getMessage}", Cause.fail(e))
          @@ ZIOAspect.annotated("stage", stage) as
          Response.json(Json.Obj("error" -> Json.Str("something went wrong")).toJson).status(Status.InternalServerError)
    }

  // ---- Pages ----

  private def resource(path: String, contentType: MediaType): Response =
    Option(getClass.getClassLoader.getResourceAsStream(s"distributeddiscussion/$path")) match
      case Some(in) =>
        val bytes = try in.readAllBytes() finally in.close()
        Response(body = Body.fromArray(bytes), headers = Headers(Header.ContentType(contentType)))
      case None => Response.text("Not found").status(Status.NotFound)

  private def page(title: String, message: String, status: Status) =
    Response.html(
      s"""<!doctype html><meta name="viewport" content="width=device-width, initial-scale=1">
         |<title>${escape(title)}</title>
         |<body style="font-family: sans-serif; max-width: 32rem; margin: 3rem auto; padding: 0 1rem">
         |<h1>${escape(title)}</h1><p>${escape(message)}</p><p><a href="/">Go to your discussions</a></p>""".stripMargin,
      status,
    )

  private def escape(s: String) =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;")

  // ---- Request bodies ----

  final case class CreateDiscussion(topic: String, targetDurationSeconds: Option[Int]) derives JsonDecoder
  final case class Rename(displayName: String) derives JsonDecoder

  private def parse[A: JsonDecoder](request: Request) =
    request.body.asString.flatMap(body => ZIO.fromEither(body.fromJson[A]).orElse(refuse(Status.BadRequest, "malformed request")))

  // ---- Handlers ----

  private def getMe(request: Request) =
    me(request).map(p =>
      obj(
        "id"          -> Json.Str(p.id.toString),
        "email"       -> Json.Str(p.email),
        "displayName" -> p.displayName.fold(Json.Null)(Json.Str(_)),
        "canCreate"   -> Json.Bool(SignedInUser.isGranted(request)),
      )
    )

  private def rename(request: Request) =
    for
      caller <- me(request)
      body   <- parse[Rename](request)
      name    = body.displayName.trim
      _      <- refuse(Status.BadRequest, "name must be 1 to 60 characters").unless(name.nonEmpty && name.length <= 60)
      _      <- ZIO.serviceWithZIO[ParticipantRepo](_.updateDisplayName(caller.id, name))
    yield obj("displayName" -> Json.Str(name))

  private def listDiscussions(request: Request) =
    for
      caller      <- me(request)
      discussions <- ZIO.serviceWithZIO[DiscussionRepo](_.findByParticipant(caller.id))
      withCounts  <- ZIO.foreach(discussions) { d =>
                       ZIO.serviceWithZIO[SegmentRepo](_.findByDiscussion(d.id)).map(segs =>
                         Json.Obj(
                           "id"                   -> Json.Str(d.id.toString),
                           "topic"                -> Json.Str(d.topic),
                           "status"               -> Json.Str(d.status),
                           "segmentCount"         -> Json.Num(segs.size),
                           "totalDurationSeconds" -> Json.Num(segs.map(_.durationSeconds).sum),
                           "createdAt"            -> Json.Str(d.createdAt.toString),
                         )
                       )
                     }
    yield obj("discussions" -> Json.Arr(withCounts*))

  private def createDiscussion(request: Request) =
    for
      caller <- me(request)
      _      <- refuse(Status.Forbidden, "starting discussions needs an invitation from Bill").unless(SignedInUser.isGranted(request))
      body   <- parse[CreateDiscussion](request)
      topic   = body.topic.trim
      _      <- refuse(Status.BadRequest, "the topic must be 1 to 200 characters").unless(topic.nonEmpty && topic.length <= 200)
      id      = UUID.randomUUID()
      now    <- Clock.instant
      _      <- ZIO.serviceWithZIO[DiscussionRepo](_.create(DiscussionRow(
                  id = id,
                  topic = topic,
                  creatorId = caller.id,
                  targetDurationSeconds = body.targetDurationSeconds.filter(_ > 0).getOrElse(600),
                  status = "open",
                  scheduledStart = None,
                  isLocked = false,
                  createdAt = now,
                  closedAt = None,
                )))
      _      <- ZIO.serviceWithZIO[DiscussionParticipantRepo](_.addParticipant(id, caller.id))
      _      <- ZIO.logInfo("Created a discussion") @@ ZIOAspect.annotated("discussion", id.toString)
    yield obj("id" -> Json.Str(id.toString))

  private def getDiscussion(rawId: String, request: Request) =
    for
      (id, _)    <- member(rawId, request)
      discussion <- ZIO.serviceWithZIO[DiscussionRepo](_.findById(id)).someOrElseZIO(refuse(Status.NotFound, "no such discussion"))
      segments   <- ZIO.serviceWithZIO[SegmentRepo](_.findByDiscussion(id))
      stick      <- ZIO.serviceWithZIO[TalkingStick](_.getState(id))
    yield obj(
      List(
        "id"                   -> Json.Str(discussion.id.toString),
        "topic"                -> Json.Str(discussion.topic),
        "status"               -> Json.Str(discussion.status),
        "segmentCount"         -> Json.Num(segments.size),
        "totalDurationSeconds" -> Json.Num(segments.map(_.durationSeconds).sum),
      ) ++ stick.heldBy.fold(List("stickFree" -> Json.Bool(true)))(h => List("stickHeldBy" -> Json.Str(h.toString)))*
    )

  private def getSegments(rawId: String, request: Request) =
    for
      (id, _)  <- member(rawId, request)
      segments <- ZIO.serviceWithZIO[SegmentRepo](_.findByDiscussion(id))
    yield obj("segments" -> Json.Arr(segments.map(s =>
      Json.Obj(
        "id"              -> Json.Str(s.id.toString),
        "durationSeconds" -> Json.Num(s.durationSeconds),
        "audioUrl"        -> Json.Str(s"/audio/${s.storageKey}"),
      )
    )*))

  private def invite(rawId: String, request: Request) =
    for
      (id, caller) <- member(rawId, request)
      token        <- ZIO.succeed {
                        val bytes = new Array[Byte](32)
                        java.security.SecureRandom().nextBytes(bytes)
                        java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)
                      }
      now          <- Clock.instant
      _            <- ZIO.serviceWithZIO[InviteLinkRepo](_.create(InviteLinkRow(UUID.randomUUID(), id, caller.id, token, now)))
    yield obj("token" -> Json.Str(token), "shareUrl" -> Json.Str(s"/join/$token"))

  /** An invite link: whoever opens it (signed in, thanks to the gate) joins the discussion. */
  private def join(token: String, request: Request) =
    for
      link       <- ZIO.serviceWithZIO[InviteLinkRepo](_.findByToken(token))
                      .someOrElseZIO(ZIO.fail(Refused(page("Invite not found", "This invite link isn't valid. Ask for a new one.", Status.NotFound))))
      discussion <- ZIO.serviceWithZIO[DiscussionRepo](_.findById(link.discussionId))
                      .someOrElseZIO(ZIO.fail(Refused(page("Invite not found", "That discussion no longer exists.", Status.NotFound))))
      _          <- ZIO.fail(Refused(page("Discussion closed", s"“${discussion.topic}” isn't taking new participants.", Status.Gone)))
                      .when(Set("closed", "published").contains(discussion.status))
      caller     <- me(request)
      _          <- ZIO.serviceWithZIO[DiscussionParticipantRepo](_.addParticipant(discussion.id, caller.id))
      _          <- ZIO.logInfo("Joined a discussion by invite") @@ ZIOAspect.annotated("discussion", discussion.id.toString)
    yield Response.redirect(URL(Path.root / "discussion" / discussion.id.toString))

  // ---- Talking stick ----

  private def stickStatus(rawId: String, request: Request) =
    for
      (id, caller) <- member(rawId, request)
      stick        <- ZIO.service[TalkingStick]
      state        <- stick.getState(id)
      cooldown     <- stick.isOnCooldown(id, caller.id)
    yield obj(
      state.heldBy.fold(List("free" -> Json.Bool(true)))(h => List("heldBy" -> Json.Str(h.toString))) ++
        state.recordingStartedAt.map(_ => "recording" -> Json.Bool(true)) ++
        cooldown.map(c => "cooldownSeconds" -> Json.Num(c))*
    )

  private def claimStick(rawId: String, request: Request) =
    for
      (id, caller) <- member(rawId, request)
      stick        <- ZIO.service[TalkingStick]
      cooldown     <- stick.isOnCooldown(id, caller.id)
      response     <- cooldown match
                        case Some(seconds) =>
                          ZIO.succeed(obj("error" -> Json.Str("cooldown"), "secondsRemaining" -> Json.Num(seconds)).status(Status.TooManyRequests))
                        case None =>
                          stick.claim(id, caller.id).map {
                            case Right(claimedAt) =>
                              obj("claimed" -> Json.Bool(true), "claimedAt" -> Json.Str(claimedAt.toString),
                                "timeoutSeconds" -> Json.Num(TalkingStick.ClaimTimeout.toSeconds))
                            case Left(heldBy) =>
                              obj("claimed" -> Json.Bool(false), "heldBy" -> Json.Str(heldBy.toString)).status(Status.Conflict)
                          }
    yield response

  private def startRecording(rawId: String, request: Request) =
    for
      (id, caller) <- member(rawId, request)
      started      <- ZIO.serviceWithZIO[TalkingStick](_.startRecording(id, caller.id))
    yield
      if started then obj("recording" -> Json.Bool(true), "maxSeconds" -> Json.Num(TalkingStick.MaxRecording.toSeconds))
      else obj("error" -> Json.Str("not_claimed_or_expired")).status(Status.BadRequest)

  /** Giving the stick back without submitting. With three or more people, that costs a lockout,
    * so nobody can hog the stick by claiming and discarding.
    */
  private def releaseStick(rawId: String, request: Request) =
    for
      (id, caller) <- member(rawId, request)
      stick        <- ZIO.service[TalkingStick]
      _            <- stick.release(id, caller.id)
      count        <- ZIO.serviceWithZIO[DiscussionParticipantRepo](_.getParticipantCount(id))
      _            <- stick.setCooldown(id, caller.id, 60).when(count >= 3)
    yield obj("released" -> Json.Bool(true))

  // ---- Audio ----

  private def uploadSegment(rawId: String, request: Request) =
    for
      (id, caller)  <- member(rawId, request)
      form          <- request.body.asMultipartForm.orElse(refuse(Status.BadRequest, "expected a multipart form"))
      audio         <- ZIO.fromOption(form.get("audio")).orElse(refuse(Status.BadRequest, "missing audio"))
      durationField <- ZIO.fromOption(form.get("duration")).orElse(refuse(Status.BadRequest, "missing duration"))
      durationText  <- durationField.asChunk.map(c => new String(c.toArray, "UTF-8").trim)
      duration      <- ZIO.fromOption(durationText.toDoubleOption.filter(d => d >= 0 && d <= 600))
                         .orElse(refuse(Status.BadRequest, s"invalid duration: $durationText"))
      audioBytes    <- audio.asChunk.map(_.toArray)
      _             <- refuse(Status.BadRequest, "empty recording").when(audioBytes.isEmpty)

      segmentId      = UUID.randomUUID()
      storageKey    <- ZIO.serviceWithZIO[AudioStorage](_.save(id, segmentId, audioBytes))
      now           <- Clock.instant
      // The row goes in first, so the episode draft rebuilt below includes this segment.
      _             <- ZIO.serviceWithZIO[SegmentRepo](_.create(SegmentRow(segmentId, id, caller.id, duration, storageKey, now)))
      // Noise reduction, silence removal and normalization. If it fails, the raw audio stands.
      processed     <- ZIO.serviceWithZIO[EpisodeService](_.processNewSegment(id, segmentId, audioBytes))
                         .map(_.processedDuration)
                         .catchAll(e =>
                           (ZIO.logWarningCause("Audio processing failed; keeping the raw recording", Cause.fail(e))
                             @@ ZIOAspect.annotated("stage", "dd-audio-processing") @@ ZIOAspect.annotated("segment", segmentId.toString))
                             .as(duration)
                         )
      _             <- ZIO.serviceWithZIO[SegmentRepo](_.updateDuration(segmentId, processed))
      stick         <- ZIO.service[TalkingStick]
      _             <- stick.release(id, caller.id)
      _             <- stick.setCooldown(id, caller.id, 30)
    yield obj("id" -> Json.Str(segmentId.toString), "storageKey" -> Json.Str(storageKey), "processedDuration" -> Json.Num(processed))

  private def rawAudio(rawId: String, filename: String, request: Request) =
    for
      (id, _) <- member(rawId, request)
      data    <- ZIO.serviceWithZIO[AudioStorage](_.load(s"$id/$filename")).orElse(refuse(Status.NotFound, "no such recording"))
    yield Response(body = Body.fromArray(data), headers = Headers(Header.ContentType(MediaType.audio.`webm`)))

  private def mp3(path: Option[java.nio.file.Path], headers: Headers = Headers.empty) =
    path match
      case Some(p) => ZIO.attemptBlocking(java.nio.file.Files.readAllBytes(p)).map(data =>
                        Response(body = Body.fromArray(data), headers = Headers(Header.ContentType(MediaType.audio.mpeg)) ++ headers))
      case None    => refuse(Status.NotFound, "not ready")

  private def processedSegment(rawId: String, rawSegment: String, request: Request) =
    for
      (id, _)   <- member(rawId, request)
      segmentId <- uuid(rawSegment.stripSuffix(".mp3"))
      path      <- ZIO.serviceWithZIO[EpisodeService](_.getProcessedSegment(id, segmentId))
      response  <- mp3(path)
    yield response

  private def episodeDraft(rawId: String, request: Request) =
    for
      (id, _)  <- member(rawId, request)
      path     <- ZIO.serviceWithZIO[EpisodeService](_.getEpisodeDraft(id))
      response <- mp3(path, Headers(Header.ContentDisposition.attachment(s"episode-draft-$id.mp3")))
    yield response

  val routes: Routes[Env, Response] = Routes(
    Method.GET / ""                                    -> handler(resource("index.html", MediaType.text.html)),
    // Client-side routing: the page reads the discussion from its URL.
    Method.GET / "discussion" / string("id")           -> handler(resource("index.html", MediaType.text.html)),
    Method.GET / "client-fastopt.js"                   -> handler(resource("client-fastopt.js", MediaType.application.javascript)),
    Method.GET / "sw.js"                               -> handler(resource("sw.js", MediaType.application.javascript)),
    Method.GET / "manifest.json"                       -> handler(resource("manifest.json", MediaType.application.json)),
    Method.GET / "platform.css"                        -> handler(com.billding.platform.pwa.WebApp.resource("platform", "platform.css", MediaType.text.css)),
    Method.GET / "join" / string("token")              -> handler((token: String, r: Request) => handle("dd-join")(join(token, r))),

    Method.GET / "api" / "me"                          -> handler((r: Request) => handle("dd-me")(getMe(r))),
    Method.PUT / "api" / "me" / "name"                 -> handler((r: Request) => handle("dd-rename")(rename(r))),
    Method.GET / "api" / "discussions"                 -> handler((r: Request) => handle("dd-list")(listDiscussions(r))),
    Method.POST / "api" / "discussions"                -> handler((r: Request) => handle("dd-create")(createDiscussion(r))),
    Method.GET / "api" / "discussions" / string("id")  -> handler((id: String, r: Request) => handle("dd-get")(getDiscussion(id, r))),
    Method.GET / "api" / "discussions" / string("id") / "segments" ->
      handler((id: String, r: Request) => handle("dd-segments")(getSegments(id, r))),
    Method.POST / "api" / "discussions" / string("id") / "segments" ->
      handler((id: String, r: Request) => handle("dd-upload")(uploadSegment(id, r))),
    Method.POST / "api" / "discussions" / string("id") / "invite" ->
      handler((id: String, r: Request) => handle("dd-invite")(invite(id, r))),
    Method.GET / "api" / "discussions" / string("id") / "episode-draft" ->
      handler((id: String, r: Request) => handle("dd-episode")(episodeDraft(id, r))),

    Method.GET / "api" / "discussions" / string("id") / "stick" ->
      handler((id: String, r: Request) => handle("dd-stick")(stickStatus(id, r))),
    Method.POST / "api" / "discussions" / string("id") / "stick" / "claim" ->
      handler((id: String, r: Request) => handle("dd-stick")(claimStick(id, r))),
    Method.POST / "api" / "discussions" / string("id") / "stick" / "start" ->
      handler((id: String, r: Request) => handle("dd-stick")(startRecording(id, r))),
    Method.POST / "api" / "discussions" / string("id") / "stick" / "release" ->
      handler((id: String, r: Request) => handle("dd-stick")(releaseStick(id, r))),

    Method.GET / "audio" / string("id") / "processed" / string("segment") ->
      handler((id: String, segment: String, r: Request) => handle("dd-audio")(processedSegment(id, segment, r))),
    Method.GET / "audio" / string("id") / string("filename") ->
      handler((id: String, filename: String, r: Request) => handle("dd-audio")(rawAudio(id, filename, r))),
  )
