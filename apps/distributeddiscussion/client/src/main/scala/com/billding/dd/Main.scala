package com.billding.dd

import org.scalajs.dom
import org.scalajs.dom.document
import com.raquo.laminar.api.L.{*, given}
import com.billding.platform.client.{Actions, AppBar, Button, Card, Field, Http, LiveUpdates, Page, Pill, Pwa, Router, Section, Text}
import zio.json.*
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.concurrent.ExecutionContext.Implicits.global

// Facade for MediaRecorder
@js.native
@JSGlobal
class MediaRecorder(
  stream: dom.MediaStream,
  options: js.UndefOr[js.Object] = js.undefined,
) extends js.Object:
  def start(): Unit                                  = js.native
  def stop(): Unit                                   = js.native
  var ondataavailable: js.Function1[dom.Event, Unit] = js.native
  var onstop: js.Function1[dom.Event, Unit]          = js.native

object Main:

  // ============ Signed-in person ============
  // The host's sign-in gate covers every page and API call (the session is a host-only cookie
  // that fetch sends on its own), so the page only asks who it is and what it may do.
  case class AuthUser(
    id: String,
    email: Option[String],
    displayName: Option[String],
    /** Holds a grant for the app, so may start discussions. Anyone signed in may join by invite. */
    canCreate: Boolean,
  )

  // ============ Replies from the API ============
  final case class MeReply(id: String, email: Option[String] = None, displayName: Option[String] = None, canCreate: Boolean = false) derives JsonDecoder
  final case class Renamed(displayName: String) derives JsonDecoder
  final case class Discussions(discussions: List[DiscussionSummary]) derives JsonDecoder
  final case class Created(id: String) derives JsonDecoder
  final case class DiscussionReply(topic: String) derives JsonDecoder
  final case class Segments(segments: List[SegmentInfo]) derives JsonDecoder
  final case class StickReply(free: Boolean = false, heldBy: Option[String] = None, recording: Boolean = false, cooldownSeconds: Option[Int] = None) derives JsonDecoder
  final case class Claimed(claimed: Boolean, timeoutSeconds: Option[Int] = None) derives JsonDecoder
  final case class Started(recording: Boolean) derives JsonDecoder
  final case class Invite(shareUrl: String) derives JsonDecoder

  val authUser = Var(Option.empty[AuthUser])

  def loadMe(): Unit =
    Http.get[MeReply]("/api/me").foreach {
      case Right(m)      => authUser.set(Some(AuthUser(m.id, m.email, m.displayName, m.canCreate)))
      case Left(problem) => errorMessage.set(Some(problem))
    }

  def rename(): Unit =
    val current = authUser.now().flatMap(_.displayName).getOrElse("")
    Option(dom.window.prompt("Your name, as others in a discussion see it:", current)).map(_.trim).filter(_.nonEmpty).foreach { name =>
      Http.put[Renamed]("/api/me/name", js.JSON.stringify(js.Dynamic.literal(displayName = name))).foreach {
        case Right(r)      => authUser.update(_.map(_.copy(displayName = Some(r.displayName))))
        case Left(problem) => errorMessage.set(Some(s"Couldn't change your name. $problem"))
      }
    }

  // Asks, then signs out of this app at the gate, which then signs out centrally.
  def logout(): Unit = com.billding.platform.client.SignOut.ask()

  // ============ App State ============
  enum AppState:
    case Home
    case InDiscussion(discussionId: String, topic: String)

  enum StickStatus:
    case Free
    case HeldByMe(claimedAt: String)
    case HeldByOther(holderId: String)
    case Recording
    case OnCooldown(seconds: Int)

  enum RecordingState:
    case Idle
    case Claiming
    case Claimed(timeoutSeconds: Int)
    case Recording
    case Recorded
    case Uploading

  /** Where the address bar says we are (platform/client's Router), so Back, reloads and shared
    * links land on the same discussion. Invite links (/join/<token>) are the server's: it adds the
    * person and redirects here.
    */
  enum Route:
    case Home
    case Discussion(id: String)

  val router: Router[Route] = Router[Route](
    () => Router.segments() match
      case List("discussion", id) => Route.Discussion(id)
      case _                      => Route.Home,
    {
      case Route.Home           => "/"
      case Route.Discussion(id) => s"/discussion/${Router.encode(id)}"
    },
    onChange = (_, to) => show(to),
  )

  def show(route: Route): Unit = route match
    case Route.Home           => appState.set(AppState.Home)
    case Route.Discussion(id) => loadDiscussion(id)

  // State vars
  val appState       = Var[AppState](AppState.Home)
  val recordingState = Var(RecordingState.Idle)
  val stickStatus    = Var[StickStatus](StickStatus.Free)
  val audioUrl       = Var(Option.empty[String])
  val audioBlob      = Var(Option.empty[dom.Blob])
  val recordingTime  = Var(0)
  val claimCountdown = Var(0)
  val errorMessage   = Var(Option.empty[String])
  val successMessage = Var(Option.empty[String])
  val segments       = Var(List.empty[SegmentInfo])

  case class SegmentInfo(id: String, durationSeconds: Double, audioUrl: String) derives JsonDecoder

  // Recording state
  var mediaRecorder: Option[MediaRecorder] = None
  var audioChunks: js.Array[dom.Blob]      = js.Array()
  var timerHandle: Option[Int]             = None
  var claimTimerHandle: Option[Int]        = None

  def main(args: Array[String]): Unit =
    // Saved for opening with no signal; a new release waits behind "Update app".
    Pwa.Offline.register()
    loadMe()
    show(router.now())
    Page.render(app)

  def app: HtmlElement =
    div(
      AppBar(
        "Discuss",
        // Your name as others hear it introduced: tap to change it.
        child <-- authUser.signal.map {
          case Some(user) =>
            button(cls := "text-button", title := "Change your name",
              user.displayName.orElse(user.email).getOrElse(""), onClick --> { _ => rename() })
          case None => emptyNode
        },
      ),
      mainTag(
        // Messages
        child <-- successMessage.signal.map {
          case Some(msg) => div(cls := "success", msg, onClick --> { _ => successMessage.set(None) })
          case None      => emptyNode
        },
        child <-- errorMessage.signal.map {
          case Some(err) => div(cls := "error", err, onClick --> { _ => errorMessage.set(None) })
          case None      => emptyNode
        },
        // Main content
        child <-- appState.signal.map {
          case AppState.Home => homeView
          case AppState.InDiscussion(id, topic) => discussionView(id, topic)
        },
      ),
    )

  // ============ Home View ============
  
  case class DiscussionSummary(
    id: String,
    topic: String,
    status: String,
    segmentCount: Int,
    totalDurationSeconds: Double,
    createdAt: String,
  ) derives JsonDecoder
  
  val recentDiscussions = Var(List.empty[DiscussionSummary])
  
  def loadRecentDiscussions(): Unit =
    Http.get[Discussions]("/api/discussions").foreach(_.foreach(d => recentDiscussions.set(d.discussions)))

  def homeView: HtmlElement =
    val topicInput = Var("")
    val discussionIdInput = Var("")
    
    div(
      cls := "home-view",
      h1("Record a podcast together"),
      // Your discussions load once we know who you are: on a fresh page that answer comes after
      // this view is up, so waiting for it here rather than checking once on mount.
      authUser.signal.map(_.isDefined).distinct --> { signedIn => if signedIn then loadRecentDiscussions() },
      
      // Only people granted the app may start discussions; anyone signed in may join by invite.
      child <-- authUser.signal.map {
        case Some(user) if user.canCreate =>
          Section("Start a discussion")(
            Field("Topic", input(
              placeholder := "What should we talk about?",
              controlled(value <-- topicInput.signal, onInput.mapToValue --> topicInput),
            )),
            Actions(Button.primary("Start it", onClick --> { _ =>
              val topic = topicInput.now()
              if topic.nonEmpty then createDiscussion(topic)
            })),
          )
        case Some(_) =>
          Section("Start a discussion")(
            Text.muted("Starting discussions is by invitation for now. To join one, open the invite link someone shared with you."),
          )
        case None => emptyNode
      },

      Section("Join a discussion")(
        Field("Discussion ID", input(
          placeholder := "From the person who started it",
          controlled(value <-- discussionIdInput.signal, onInput.mapToValue --> discussionIdInput),
        )),
        Actions(Button("Join", onClick --> { _ =>
          val id = discussionIdInput.now()
          if id.nonEmpty then router.go(Route.Discussion(id))
        })),
      ),

      // Your discussions (only when signed in)
      child <-- authUser.signal.combineWith(recentDiscussions.signal).map {
        case (Some(_), discussions) if discussions.nonEmpty =>
          Section("Your discussions")(div(cls := "discussion-list", discussions.map(discussionCard)))
        case (Some(_), Nil) =>
          Section("Your discussions")(Text.muted("None yet. Start one, or open an invite link."))
        case (None, _) => emptyNode
      },
    )

  def discussionCard(d: DiscussionSummary): HtmlElement =
    val durationMinutes = (d.totalDurationSeconds / 60).toInt
    val durationSeconds = (d.totalDurationSeconds % 60).toInt
    val segments        = if d.segmentCount == 1 then "1 segment" else s"${d.segmentCount} segments"
    Card(
      cls := "discussion-card",
      role := "button",
      tabIndex := 0,
      onClick --> { _ => router.go(Route.Discussion(d.id)) },
      div(
        cls := "discussion-card-header",
        span(cls := "discussion-topic", d.topic),
        if d.status == "open" then Pill.good(d.status) else Pill(d.status),
      ),
      p(cls := "muted discussion-card-stats", s"$segments · ${durationMinutes}m ${durationSeconds}s"),
    )

  // ============ Discussion View ============
  def discussionView(discussionId: String, topic: String): HtmlElement =
    div(
      cls := "discussion-view",
      // The first message from the server loads the stick and the segments.
      onMountCallback(_ => watchDiscussion(discussionId)),
      onUnmountCallback(_ => stopWatching()),
      
      div(
        cls := "discussion-header",
        button(
          cls := "text-button btn-back",
          "← Back",
          onClick --> { _ =>
            stopWatching()
            router.go(Route.Home)
          },
        ),
        h2(topic),
        div(
          cls := "discussion-id-row",
          span(cls := "discussion-id", s"ID: $discussionId"),
          button(
            cls := "button small",
            title := "Copy discussion ID",
            "Copy ID",
            onClick --> { _ =>
              dom.window.navigator.clipboard.writeText(discussionId)
              successMessage.set(Some("Discussion ID copied!"))
            },
          ),
        ),
        
        // Share invite button (only for logged in users)
        child <-- authUser.signal.map {
          case Some(_) =>
            button(
              cls := "button",
              "Share invite",
              onClick --> { _ => generateAndShareInvite(discussionId) },
            )
          case None => emptyNode
        },
      ),
      
      // Stick status indicator
      div(
        cls := "stick-status",
        child <-- stickStatus.signal.map {
          case StickStatus.Free => span(cls := "status-free", "🟢 Stick is free")
          case StickStatus.HeldByMe(_) => span(cls := "status-mine", "🎤 You have the stick")
          case StickStatus.HeldByOther(_) => span(cls := "status-taken", "🔴 Stick is taken")
          case StickStatus.Recording => span(cls := "status-recording", "🔴 Recording...")
          case StickStatus.OnCooldown(s) => span(cls := "status-cooldown", s"⏳ Cooldown: ${s}s")
        },
      ),
      
      // Recording card (only for logged in users)
      child <-- authUser.signal.map {
        case Some(_) =>
          div(
            cls := "status-card",
            child <-- recordingState.signal.combineWith(stickStatus.signal).map { (recState, stickSt) =>
              (recState, stickSt) match
                case (RecordingState.Idle, StickStatus.Free) => statusIdle(discussionId)
                case (RecordingState.Idle, StickStatus.OnCooldown(s)) => statusCooldown(s)
                case (RecordingState.Idle, StickStatus.HeldByOther(_)) => statusWaiting
                case (RecordingState.Claiming, _) => statusClaiming
                case (RecordingState.Claimed(timeout), _) => statusClaimed(discussionId, timeout)
                case (RecordingState.Recording, _) => statusRecording
                case (RecordingState.Recorded, _) => statusRecorded(discussionId)
                case (RecordingState.Uploading, _) => statusUploading
                case _ => statusIdle(discussionId)
            },
          )
        case None => emptyNode
      },
      
      // Playback preview (for just-recorded segment)
      child <-- audioUrl.signal.map {
        case Some(url) => playbackSection(url)
        case None      => emptyNode
      },
      
      // Episode So Far player
      child <-- segments.signal.map { segs =>
        if segs.nonEmpty then episodeDraftSection(discussionId)
        else emptyNode
      },
      
      // Individual Segments list
      Section("Segments")(
        children <-- segments.signal.map { segs =>
          if segs.isEmpty then List(Text.muted("Nothing recorded yet. Take the stick and go first."))
          else segs.zipWithIndex.map { case (seg, i) => segmentCard(i + 1, seg) }
        },
      ),
    )

  def episodeDraftSection(discussionId: String): HtmlElement =
    val audioUrl = Var(Option.empty[String])
    val loading = Var(true)
    
    // Fetch audio with auth headers and create blob URL
    def loadEpisodeDraft(): Unit =
      val init = new dom.RequestInit {}
      init.method = dom.HttpMethod.GET
      dom.fetch(s"/api/discussions/$discussionId/episode-draft", init).toFuture
        .flatMap { response =>
          if response.ok then
            response.blob().toFuture.map { blob =>
              val url = dom.URL.createObjectURL(blob)
              audioUrl.set(Some(url))
              loading.set(false)
            }
          else
            loading.set(false)
            scala.concurrent.Future.unit
        }
        .recover { case _ => loading.set(false) }
    
    Section("Episode so far")(
      cls := "episode-draft-section",
      Text.muted("Every segment so far, joined and cleaned up."),
      onMountCallback { _ => loadEpisodeDraft() },
      child <-- audioUrl.signal.combineWith(loading.signal).map {
        case (Some(url), _) =>
          audioTag(
            src := url,
            onMountCallback { ctx =>
              ctx.thisNode.ref.asInstanceOf[dom.html.Audio].controls = true
            },
          )
        case (None, true) => Text.muted("Loading the episode…")
        case (None, false) => Text.muted("The episode isn't ready yet.")
      },
    )

  def generateAndShareInvite(discussionId: String): Unit =
    Http.post[Invite](s"/api/discussions/$discussionId/invite", "{}").foreach {
      case Right(invite) =>
        val shareUrl = s"${dom.window.location.origin}${invite.shareUrl}"
        // Try Web Share API first (check like cb-bus does)
        if js.typeOf(dom.window.navigator.asInstanceOf[js.Dynamic].share) != "undefined" then
          val shareData = js.Dynamic.literal(
            title = "Join my discussion!",
            text = "You're invited to join a Distributed Discussion",
            url = shareUrl,
          )
          dom.window.navigator.asInstanceOf[js.Dynamic].share(shareData)
          successMessage.set(Some("Share the invite link with whoever should join."))
        else
          // Fallback: copy to clipboard
          dom.window.navigator.clipboard.writeText(shareUrl)
          successMessage.set(Some(s"Invite link copied: $shareUrl"))
      case Left(problem) => errorMessage.set(Some(s"Couldn't make an invite link. $problem"))
    }

  def segmentCard(index: Int, seg: SegmentInfo): HtmlElement =
    div(
      cls := "segment-card",
      span(s"Segment $index"),
      span(cls := "duration", f"${seg.durationSeconds}%.1fs"),
      audioTag(
        src := seg.audioUrl,
        onMountCallback { ctx =>
          ctx.thisNode.ref.asInstanceOf[dom.html.Audio].controls = true
        },
      ),
    )

  def statusIdle(discussionId: String): HtmlElement =
    div(
      p("Ready to record."),
      button(
        cls := "button primary",
        "🎤 Start Recording",
        onClick --> { _ => claimAndRecord(discussionId) },
      ),
    )

  def statusCooldown(seconds: Int): HtmlElement =
    div(
      p(s"⏳ You're on cooldown."),
      p(cls := "cooldown-timer", s"${seconds}s remaining"),
    )

  def statusWaiting: HtmlElement =
    div(
      p("Someone else has the stick."),
      p("Waiting for them to finish..."),
    )

  def statusClaiming: HtmlElement =
    div(
      p("Claiming the stick..."),
      div(cls := "spinner"),
    )

  def statusClaimed(discussionId: String, timeout: Int): HtmlElement =
    div(
      p("✅ You claimed the stick!"),
      p(
        cls := "claim-countdown",
        child.text <-- claimCountdown.signal.map(c => s"Start recording in ${c}s or lose it!"),
      ),
      button(
        cls := "button primary pulse",
        "🎙️ Start Recording NOW",
        onClick --> { _ => startRecordingFlow(discussionId) },
      ),
    )

  def statusRecording: HtmlElement =
    div(
      p(cls := "recording-indicator", "🔴 Recording..."),
      p(
        cls := "timer",
        child.text <-- recordingTime.signal.map(t => f"${t / 60}%d:${t % 60}%02d"),
      ),
      button(
        cls := "button danger",
        "⏹️ Stop Recording",
        onClick --> { _ => stopRecording() },
      ),
    )

  def statusRecorded(discussionId: String): HtmlElement =
    div(
      p("✅ Recording complete!"),
      div(
        cls := "button-group",
        button(
          cls := "button",
          "🗑️ Discard",
          onClick --> { _ => discardRecording(discussionId) },
        ),
        button(
          cls := "button primary",
          "📤 Submit",
          onClick --> { _ => submitRecording(discussionId) },
        ),
      ),
    )

  def statusUploading: HtmlElement =
    div(
      p("Uploading..."),
      div(cls := "spinner"),
    )

  def playbackSection(url: String): HtmlElement =
    div(
      cls := "playback-section",
      h3("Preview"),
      audioTag(
        src := url,
        onMountCallback { ctx =>
          ctx.thisNode.ref.asInstanceOf[dom.html.Audio].controls = true
        },
      ),
    )

  // ============ API Calls ============

  def createDiscussion(topic: String): Unit =
    authUser.now() match
      case Some(_) =>
        Http.post[Created]("/api/discussions", js.JSON.stringify(js.Dynamic.literal(topic = topic))).foreach {
          case Right(c) =>
            router.go(Route.Discussion(c.id))
          case Left(problem) => errorMessage.set(Some(s"Couldn't start the discussion. $problem"))
        }
      case None =>
        errorMessage.set(Some("Still loading, try again in a moment"))

  def loadDiscussion(id: String): Unit =
    Http.get[DiscussionReply](s"/api/discussions/$id").foreach {
      case Right(d) =>
        appState.set(AppState.InDiscussion(id, d.topic))
      case Left(problem) => errorMessage.set(Some(s"Couldn't open that discussion. $problem"))
    }

  def loadSegments(discussionId: String): Unit =
    Http.get[Segments](s"/api/discussions/$discussionId/segments").foreach(_.foreach(s => segments.set(s.segments)))

  // ============ Live updates ============
  // The server says when the stick or the segments change (platform/client's LiveUpdates), and
  // the page fetches just that part. Its first message on every connection loads both, so a page
  // that was offline or asleep catches up.

  final case class Changed(stick: Boolean = false, segments: Boolean = false) derives JsonDecoder

  var live: Option[LiveUpdates[Changed]] = None
  var lastSegmentCount: Int             = 0
  var cooldownTimer: Option[Int]        = None

  def watchDiscussion(discussionId: String): Unit =
    stopWatching()
    live = Some(LiveUpdates.connect[Changed](s"/api/discussions/$discussionId/live") { changed =>
      if changed.stick then refreshStick(discussionId)
      if changed.segments then refreshSegments(discussionId)
    })

  def stopWatching(): Unit =
    live.foreach(_.close())
    live = None
    stopCooldown()

  def refreshSegments(discussionId: String): Unit =
    Http.get[Segments](s"/api/discussions/$discussionId/segments").foreach(_.foreach { s =>
      // Only update if count changed (avoid unnecessary re-renders)
      if s.segments.length != lastSegmentCount then
        lastSegmentCount = s.segments.length
        segments.set(s.segments)
    })

  def refreshStick(discussionId: String): Unit =
    Http.get[StickReply](s"/api/discussions/$discussionId/stick").foreach(_.foreach { s =>
      s.cooldownSeconds.filter(_ > 0) match
        case Some(seconds) => startCooldown(discussionId, seconds)
        case None =>
          stopCooldown()
          stickStatus.set(
            if s.free then StickStatus.Free
            else
              s.heldBy match
                case Some(holder) if authUser.now().map(_.id).contains(holder) =>
                  if s.recording then StickStatus.Recording else StickStatus.HeldByMe("")
                case Some(holder) => StickStatus.HeldByOther(holder)
                case None         => StickStatus.Free
          )
    })

  /** Counts the caller's cooldown down on the page (only they have it, so no one else's change
    * ends it), and checks the stick once it's over.
    */
  def startCooldown(discussionId: String, seconds: Int): Unit =
    stopCooldown()
    stickStatus.set(StickStatus.OnCooldown(seconds))
    cooldownTimer = Some(dom.window.setInterval(
      () =>
        stickStatus.now() match
          case StickStatus.OnCooldown(left) if left > 1 => stickStatus.set(StickStatus.OnCooldown(left - 1))
          case _ =>
            stopCooldown()
            refreshStick(discussionId)
      ,
      1000,
    ))

  def stopCooldown(): Unit =
    cooldownTimer.foreach(dom.window.clearInterval)
    cooldownTimer = None

  def claimAndRecord(discussionId: String): Unit =
    claim(discussionId) { _ =>
      // Immediately start recording (skip the countdown)
      stickStatus.set(StickStatus.HeldByMe(""))
      startRecordingFlow(discussionId)
    }

  def claimStick(discussionId: String): Unit =
    claim(discussionId) { claimed =>
      val timeout = claimed.timeoutSeconds.getOrElse(5)
      recordingState.set(RecordingState.Claimed(timeout))
      stickStatus.set(StickStatus.HeldByMe(""))
      startClaimCountdown(discussionId, timeout)
    }

  /** Asks for the stick. If someone has it or it's the caller's cooldown, says so and shows the
    * stick as it is now.
    */
  private def claim(discussionId: String)(claimed: Claimed => Unit): Unit =
    recordingState.set(RecordingState.Claiming)
    errorMessage.set(None)
    Http.post[Claimed](s"/api/discussions/$discussionId/stick/claim", "{}").foreach {
      case Right(c) if c.claimed => claimed(c)
      case other =>
        errorMessage.set(Some(other.left.getOrElse("Someone else has the stick.")))
        recordingState.set(RecordingState.Idle)
        refreshStick(discussionId)
    }

  def startClaimCountdown(discussionId: String, seconds: Int): Unit =
    claimCountdown.set(seconds)
    claimTimerHandle = Some(dom.window.setInterval(
      () => {
        val current = claimCountdown.now()
        if current <= 1 then
          // Time's up - lost the claim
          stopClaimCountdown()
          recordingState.set(RecordingState.Idle)
          errorMessage.set(Some("Claim expired - you didn't start recording in time"))
        else
          claimCountdown.update(_ - 1)
      },
      1000,
    ))

  def stopClaimCountdown(): Unit =
    claimTimerHandle.foreach(dom.window.clearInterval(_))
    claimTimerHandle = None

  // ============ Recording ============

  def startRecordingFlow(discussionId: String): Unit =
    stopClaimCountdown()
    Http.post[Started](s"/api/discussions/$discussionId/stick/start", "{}").foreach {
      case Right(s) if s.recording =>
        // Now request mic and start
        val mediaConstraints = js.Dynamic.literal(audio = true)
        dom.window.navigator.mediaDevices
          .getUserMedia(mediaConstraints.asInstanceOf[dom.MediaStreamConstraints])
          .toFuture
          .onComplete {
            case scala.util.Success(stream) => startRecording(stream)
            case scala.util.Failure(_) =>
              // No microphone, or it was refused: give the stick back rather than sit on it.
              discardRecording(discussionId)
              errorMessage.set(Some("Recording needs your microphone. Allow it for this site and try again."))
          }
      case other =>
        errorMessage.set(Some(other.left.getOrElse("Couldn't start recording. Claim the stick again.")))
        recordingState.set(RecordingState.Idle)
    }

  def startRecording(stream: dom.MediaStream): Unit =
    audioChunks = js.Array()

    val options  = js.Dynamic.literal(mimeType = "audio/webm")
    val recorder = new MediaRecorder(stream, options)

    recorder.ondataavailable = { (event: dom.Event) =>
      val blobEvent = event.asInstanceOf[js.Dynamic]
      val data      = blobEvent.data.asInstanceOf[dom.Blob]
      if data.size > 0 then audioChunks.push(data)
    }

    recorder.onstop = { (_: dom.Event) =>
      stream.getTracks().foreach(_.stop())

      val blobOptions = js.Dynamic.literal(`type` = "audio/webm")
      val blob        = new dom.Blob(audioChunks, blobOptions.asInstanceOf[dom.BlobPropertyBag])
      val url         = dom.URL.createObjectURL(blob)
      
      audioUrl.set(Some(url))
      audioBlob.set(Some(blob))
      recordingState.set(RecordingState.Recorded)

      timerHandle.foreach(dom.window.clearInterval(_))
      timerHandle = None
    }

    recorder.start()
    mediaRecorder = Some(recorder)
    recordingState.set(RecordingState.Recording)
    stickStatus.set(StickStatus.Recording)
    recordingTime.set(0)

    val handle = dom.window.setInterval(
      () => {
        recordingTime.update(_ + 1)
        // Auto-stop at 30 seconds
        if recordingTime.now() >= 30 then
          stopRecording()
      },
      1000,
    )
    timerHandle = Some(handle)

  def stopRecording(): Unit =
    mediaRecorder.foreach(_.stop())
    mediaRecorder = None

  def discardRecording(discussionId: String): Unit =
    authUser.now().foreach { user =>
      val init = new dom.RequestInit {}
      init.method = dom.HttpMethod.POST
      dom.fetch(s"/api/discussions/$discussionId/stick/release", init)
    }
    
    audioUrl.now().foreach(dom.URL.revokeObjectURL)
    audioUrl.set(None)
    audioBlob.set(None)
    recordingTime.set(0)
    recordingState.set(RecordingState.Idle)

  def submitRecording(discussionId: String): Unit =
    (audioBlob.now(), authUser.now()) match
      case (Some(blob), Some(user)) =>
        recordingState.set(RecordingState.Uploading)
        
        val formData = new dom.FormData()
        formData.append("audio", blob, "recording.webm")
        formData.append("duration", recordingTime.now().toString)
        
        val init = new dom.RequestInit {}
        init.method = dom.HttpMethod.POST
        init.body = formData
        
        dom.fetch(s"/api/discussions/$discussionId/segments", init).toFuture
          .flatMap { response =>
            if response.ok then
              response.json().toFuture.map { _ =>
                audioUrl.now().foreach(dom.URL.revokeObjectURL)
                audioUrl.set(None)
                audioBlob.set(None)
                recordingTime.set(0)
                recordingState.set(RecordingState.Idle)
                loadSegments(discussionId)
              }
            else
              response.text().toFuture.map { errorText =>
                val why = errorText.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse(s"Something went wrong (${response.status}).")
                errorMessage.set(Some(s"Couldn't upload the recording. $why"))
                recordingState.set(RecordingState.Recorded)
              }
          }
          .recover { case e: Throwable =>
            errorMessage.set(Some("Couldn't upload the recording. Check your connection and try again."))
            recordingState.set(RecordingState.Recorded)
          }
      case (None, _) =>
        errorMessage.set(Some("No recording to submit"))
      case (_, None) =>
        errorMessage.set(Some("Please login first"))
