package com.billding.dd

import org.scalajs.dom
import org.scalajs.dom.document
import com.raquo.laminar.api.L.{*, given}
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{Success, Failure}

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

  // Helper to handle both null and undefined from JSON
  def optString(v: js.Dynamic): Option[String] =
    if js.isUndefined(v) || v == null then None
    else Some(v.asInstanceOf[String])

  val authUser = Var(Option.empty[AuthUser])

  def loadMe(): Unit =
    dom.fetch("/api/me").toFuture
      .flatMap(_.json().toFuture)
      .foreach { response =>
        val p = response.asInstanceOf[js.Dynamic]
        authUser.set(Some(AuthUser(
          id = p.id.asInstanceOf[String],
          email = optString(p.email),
          displayName = optString(p.displayName),
          canCreate = p.canCreate.asInstanceOf[js.UndefOr[Boolean]].toOption.getOrElse(false),
        )))
      }

  def rename(): Unit =
    val current = authUser.now().flatMap(_.displayName).getOrElse("")
    Option(dom.window.prompt("Your name, as others in a discussion see it:", current)).map(_.trim).filter(_.nonEmpty).foreach { name =>
      val init = new dom.RequestInit {}
      init.method = dom.HttpMethod.PUT
      init.headers = getAuthHeaders
      init.body = js.JSON.stringify(js.Dynamic.literal(displayName = name))
      dom.fetch("/api/me/name", init).toFuture.foreach { response =>
        if response.ok then authUser.update(_.map(_.copy(displayName = Some(name))))
        else errorMessage.set(Some("Couldn't change your name"))
      }
    }

  // Signs out of this app at the gate, which then signs out centrally.
  def logout(): Unit =
    dom.window.location.href = "/auth/logout"

  def getAuthHeaders: js.Dictionary[String] =
    js.Dictionary("Content-Type" -> "application/json")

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

  case class SegmentInfo(id: String, durationSeconds: Double, audioUrl: String)

  // Recording state
  var mediaRecorder: Option[MediaRecorder] = None
  var audioChunks: js.Array[dom.Blob]      = js.Array()
  var timerHandle: Option[Int]             = None
  var pollHandle: Option[Int]              = None
  var claimTimerHandle: Option[Int]        = None

  def main(args: Array[String]): Unit =
    loadMe()
    checkUrlForDiscussion()
    val appContainer = document.getElementById("app")
    appContainer.innerHTML = "" // the page's own "Loading..." placeholder; render only appends
    render(appContainer, app)

  def checkUrlForDiscussion(): Unit =
    // Invite links (/join/<token>) are handled by the server, which adds the person and
    // redirects here. Check for /discussion/:id in path
    val path = dom.window.location.pathname
    if path.startsWith("/discussion/") then
      val discussionId = path.stripPrefix("/discussion/")
      if discussionId.nonEmpty then
        loadDiscussion(discussionId)

  def app: HtmlElement =
    div(
      cls := "container",
      // Header with auth status
      headerBar,
      h1("🎙️ Distributed Discussion"),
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
    )

  def headerBar: HtmlElement =
    div(
      cls := "header-bar",
      child <-- authUser.signal.map {
        case Some(user) =>
          div(
            cls := "user-info",
            span(
              title := "Change your name",
              cursor := "pointer",
              s"👤 ${user.displayName.orElse(user.email).getOrElse("")}",
              onClick --> { _ => rename() },
            ),
            button(cls := "btn-small", "Sign out", onClick --> { _ => logout() }),
          )
        case None => emptyNode
      },
    )

  // ============ Home View ============
  
  case class DiscussionSummary(
    id: String,
    topic: String,
    status: String,
    segmentCount: Int,
    totalDurationSeconds: Double,
    createdAt: String,
  )
  
  val recentDiscussions = Var(List.empty[DiscussionSummary])
  
  def loadRecentDiscussions(): Unit =
    val init = new dom.RequestInit {}
    init.method = dom.HttpMethod.GET
    init.headers = getAuthHeaders
    dom.fetch("/api/discussions", init).toFuture
      .flatMap(_.json().toFuture)
      .foreach { response =>
        val data = response.asInstanceOf[js.Dynamic]
        val discsArray = data.discussions.asInstanceOf[js.Array[js.Dynamic]]
        val discsList = discsArray.map { d =>
          DiscussionSummary(
            id = d.id.asInstanceOf[String],
            topic = d.topic.asInstanceOf[String],
            status = d.status.asInstanceOf[String],
            segmentCount = d.segmentCount.asInstanceOf[Int],
            totalDurationSeconds = d.totalDurationSeconds.asInstanceOf[Double],
            createdAt = d.createdAt.asInstanceOf[String],
          )
        }.toList
        recentDiscussions.set(discsList)
      }
  
  def homeView: HtmlElement =
    val topicInput = Var("")
    val discussionIdInput = Var("")
    
    div(
      cls := "home-view",
      onMountCallback { _ =>
        // Load recent discussions when home view mounts (if logged in)
        if authUser.now().isDefined then loadRecentDiscussions()
      },
      
      // Only people granted the app may start discussions; anyone signed in may join by invite.
      child <-- authUser.signal.map {
        case Some(user) if user.canCreate =>
          div(
            cls := "card",
            h3("Start a New Discussion"),
            input(
              cls := "input",
              placeholder := "Enter a topic...",
              controlled(
                value <-- topicInput.signal,
                onInput.mapToValue --> topicInput,
              ),
            ),
            button(
              cls := "btn primary",
              "Create Discussion",
              onClick --> { _ =>
                val topic = topicInput.now()
                if topic.nonEmpty then createDiscussion(topic)
              },
            ),
          )
        case Some(_) =>
          div(
            cls := "card",
            h3("Start a New Discussion"),
            p("Starting discussions is by invitation for now. To join one, open the invite link someone shared with you."),
          )
        case None => emptyNode
      },
      
      div(
        cls := "card",
        h3("Join Existing Discussion"),
        input(
          cls := "input",
          placeholder := "Enter discussion ID...",
          controlled(
            value <-- discussionIdInput.signal,
            onInput.mapToValue --> discussionIdInput,
          ),
        ),
        button(
          cls := "btn secondary",
          "Join",
          onClick --> { _ =>
            val id = discussionIdInput.now()
            if id.nonEmpty then loadDiscussion(id)
          },
        ),
      ),
      
      // Recent Discussions section (only shown when logged in)
      child <-- authUser.signal.combineWith(recentDiscussions.signal).map {
        case (Some(_), discussions) if discussions.nonEmpty =>
          div(
            cls := "card recent-discussions",
            h3("📚 Recent Discussions"),
            div(
              cls := "discussion-list",
              discussions.map(discussionCard),
            ),
          )
        case (Some(_), Nil) =>
          div(
            cls := "card recent-discussions",
            h3("📚 Recent Discussions"),
            p(cls := "empty-state", "No discussions yet. Create one to get started!"),
          )
        case (None, _) => emptyNode
      },
    )
  
  def discussionCard(d: DiscussionSummary): HtmlElement =
    val durationMinutes = (d.totalDurationSeconds / 60).toInt
    val durationSeconds = (d.totalDurationSeconds % 60).toInt
    div(
      cls := "discussion-card",
      onClick --> { _ => loadDiscussion(d.id) },
      div(
        cls := "discussion-card-header",
        span(cls := "discussion-topic", d.topic),
        span(cls := s"discussion-status status-${d.status}", d.status),
      ),
      div(
        cls := "discussion-card-stats",
        span(s"🎙️ ${d.segmentCount} segments"),
        span(s"⏱️ ${durationMinutes}m ${durationSeconds}s"),
      ),
    )

  // ============ Discussion View ============
  def discussionView(discussionId: String, topic: String): HtmlElement =
    div(
      cls := "discussion-view",
      onMountCallback { _ => 
        loadSegments(discussionId)
        startPollingStick(discussionId)
      },
      onUnmountCallback { _ =>
        stopPollingStick()
      },
      
      div(
        cls := "discussion-header",
        button(
          cls := "btn-back",
          "← Back",
          onClick --> { _ => 
            stopPollingStick()
            appState.set(AppState.Home) 
          },
        ),
        h2(topic),
        div(
          cls := "discussion-id-row",
          span(cls := "discussion-id", s"ID: $discussionId"),
          button(
            cls := "btn-copy",
            title := "Copy discussion ID",
            "📋",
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
              cls := "btn secondary",
              "📤 Share Invite",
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
      div(
        cls := "segments-section",
        h3("Individual Segments"),
        children <-- segments.signal.map { segs =>
          if segs.isEmpty then List(p("No segments yet. Be the first to contribute!"))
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
      init.headers = getAuthHeaders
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
    
    div(
      cls := "episode-draft-section",
      h3("🎧 Episode So Far"),
      p(cls := "episode-draft-desc", "Listen to all segments combined (processed with noise reduction)"),
      onMountCallback { _ => loadEpisodeDraft() },
      child <-- audioUrl.signal.combineWith(loading.signal).map {
        case (Some(url), _) =>
          audioTag(
            src := url,
            onMountCallback { ctx =>
              ctx.thisNode.ref.asInstanceOf[dom.html.Audio].controls = true
            },
          )
        case (None, true) => span("Loading episode...")
        case (None, false) => span("Episode draft not available")
      },
    )

  def generateAndShareInvite(discussionId: String): Unit =
    dom.console.log(s"generateAndShareInvite called for discussion: $discussionId")
    authUser.now() match
      case Some(user) =>
        dom.console.log(s"User found: ${user.id}, making API call...")
        val init = new dom.RequestInit {}
        init.method = dom.HttpMethod.POST
        
        val url = s"/api/discussions/$discussionId/invite"
        dom.console.log(s"Fetching: $url")
        dom.fetch(url, init).toFuture
          .flatMap { response =>
            dom.console.log(s"Response status: ${response.status}")
            if response.ok then response.json().toFuture
            else response.text().toFuture.flatMap(err => scala.concurrent.Future.failed(new Exception(err)))
          }
          .onComplete {
            case Success(response) =>
              dom.console.log(s"Success response: ${js.JSON.stringify(response.asInstanceOf[js.Any])}")
              val data = response.asInstanceOf[js.Dynamic]
              val shareUrl = s"${dom.window.location.origin}${data.shareUrl.asInstanceOf[String]}"
              
              // Try Web Share API first (check like cb-bus does)
              if js.typeOf(dom.window.navigator.asInstanceOf[js.Dynamic].share) != "undefined" then
                val shareData = js.Dynamic.literal(
                  title = "Join my discussion!",
                  text = "You're invited to join a Distributed Discussion",
                  url = shareUrl,
                )
                dom.window.navigator.asInstanceOf[js.Dynamic].share(shareData)
                successMessage.set(Some("📤 Share dialog opened!"))
              else
                // Fallback: copy to clipboard
                dom.window.navigator.clipboard.writeText(shareUrl)
                successMessage.set(Some(s"📋 Invite link copied! $shareUrl"))
            case Failure(e) =>
              dom.console.log(s"Failure: ${e.getMessage}")
              errorMessage.set(Some(s"Failed to generate invite: ${e.getMessage}"))
          }
      case None =>
        dom.console.log("No user found!")
        errorMessage.set(Some("Still loading, try again in a moment"))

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
        cls := "btn primary",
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
        cls := "btn primary pulse",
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
        cls := "btn danger",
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
          cls := "btn secondary",
          "🗑️ Discard",
          onClick --> { _ => discardRecording(discussionId) },
        ),
        button(
          cls := "btn primary",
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
      case Some(user) =>
        val init = new dom.RequestInit {}
        init.method = dom.HttpMethod.POST
        init.headers = getAuthHeaders
        init.body = js.JSON.stringify(js.Dynamic.literal(topic = topic))

        dom.fetch("/api/discussions", init).toFuture
          .flatMap { response =>
            if response.ok then
              response.json().toFuture.map { data =>
                val id = data.asInstanceOf[js.Dynamic].id.asInstanceOf[String]
                dom.window.history.pushState(null, "", s"/discussion/$id")
                appState.set(AppState.InDiscussion(id, topic))
              }
            else response.text().toFuture.map(err => errorMessage.set(Some(s"Couldn't start the discussion: $err")))
          }
      case None =>
        errorMessage.set(Some("Please login first"))

  def loadDiscussion(id: String): Unit =
    val init = new dom.RequestInit {}
    init.method = dom.HttpMethod.GET
    init.headers = getAuthHeaders
    dom.fetch(s"/api/discussions/$id", init).toFuture
      .flatMap { response =>
        if response.ok then
          response.json().toFuture.map { data =>
            val d = data.asInstanceOf[js.Dynamic]
            val topic = d.topic.asInstanceOf[String]
            // Update URL with discussion ID for easy refresh/sharing
            dom.window.history.pushState(null, "", s"/discussion/$id")
            appState.set(AppState.InDiscussion(id, topic))
          }
        else
          response.text().toFuture.map { errText =>
            errorMessage.set(Some(s"Failed to load discussion: $errText"))
          }
      }
      .recover { case e: Throwable =>
        errorMessage.set(Some(s"Error: ${e.getMessage}"))
      }

  def loadSegments(discussionId: String): Unit =
    val init = new dom.RequestInit {}
    init.method = dom.HttpMethod.GET
    init.headers = getAuthHeaders
    dom.fetch(s"/api/discussions/$discussionId/segments", init).toFuture
      .flatMap(_.json().toFuture)
      .foreach { response =>
        val data = response.asInstanceOf[js.Dynamic]
        val segsArray = data.segments.asInstanceOf[js.Array[js.Dynamic]]
        val segsList = segsArray.map { s =>
          SegmentInfo(
            id = s.id.asInstanceOf[String],
            durationSeconds = s.durationSeconds.asInstanceOf[Double],
            audioUrl = s.audioUrl.asInstanceOf[String],
          )
        }.toList
        segments.set(segsList)
      }

  // ============ Polling ============
  
  var segmentPollHandle: Option[Int] = None
  var lastSegmentCount: Int = 0

  def startPollingStick(discussionId: String): Unit =
    pollStickStatus(discussionId) // Initial poll
    pollHandle = Some(dom.window.setInterval(
      () => pollStickStatus(discussionId),
      2000, // Poll stick every 2 seconds
    ))
    // Also poll segments less frequently
    segmentPollHandle = Some(dom.window.setInterval(
      () => pollSegments(discussionId),
      5000, // Poll segments every 5 seconds
    ))

  def stopPollingStick(): Unit =
    pollHandle.foreach(dom.window.clearInterval(_))
    pollHandle = None
    segmentPollHandle.foreach(dom.window.clearInterval(_))
    segmentPollHandle = None
  
  def pollSegments(discussionId: String): Unit =
    val init = new dom.RequestInit {}
    init.method = dom.HttpMethod.GET
    init.headers = getAuthHeaders
    dom.fetch(s"/api/discussions/$discussionId/segments", init).toFuture
      .flatMap(_.json().toFuture)
      .foreach { response =>
        val data = response.asInstanceOf[js.Dynamic]
        val segsArray = data.segments.asInstanceOf[js.Array[js.Dynamic]]
        // Only update if count changed (avoid unnecessary re-renders)
        if segsArray.length != lastSegmentCount then
          lastSegmentCount = segsArray.length
          val segsList = segsArray.map { s =>
            SegmentInfo(
              id = s.id.asInstanceOf[String],
              durationSeconds = s.durationSeconds.asInstanceOf[Double],
              audioUrl = s.audioUrl.asInstanceOf[String],
            )
          }.toList
          segments.set(segsList)
      }

  def pollStickStatus(discussionId: String): Unit =
    val init = new dom.RequestInit {}
    init.method = dom.HttpMethod.GET
    init.headers = getAuthHeaders
    dom.fetch(s"/api/discussions/$discussionId/stick", init).toFuture
      .flatMap(_.json().toFuture)
      .foreach { response =>
        val data = response.asInstanceOf[js.Dynamic]
        
        // Check cooldown first
        val cooldownSeconds = data.cooldownSeconds.asInstanceOf[js.UndefOr[Int]].toOption
        cooldownSeconds match
          case Some(s) if s > 0 =>
            stickStatus.set(StickStatus.OnCooldown(s))
          case _ =>
            // Check if free
            val free = data.free.asInstanceOf[js.UndefOr[Boolean]].toOption.getOrElse(false)
            if free then
              stickStatus.set(StickStatus.Free)
            else
              val heldBy = data.heldBy.asInstanceOf[js.UndefOr[String]].toOption
              val recording = data.recording.asInstanceOf[js.UndefOr[Boolean]].toOption.getOrElse(false)
              val myId = authUser.now().map(_.id)
              heldBy match
                case Some(holder) if myId.contains(holder) =>
                  if recording then stickStatus.set(StickStatus.Recording)
                  else stickStatus.set(StickStatus.HeldByMe(""))
                case Some(holder) =>
                  stickStatus.set(StickStatus.HeldByOther(holder))
                case None =>
                  stickStatus.set(StickStatus.Free)
      }

  // ============ Stick Claiming ============

  def claimAndRecord(discussionId: String): Unit =
    authUser.now() match
      case Some(user) =>
        recordingState.set(RecordingState.Claiming)
        errorMessage.set(None)
        
        val init = new dom.RequestInit {}
        init.method = dom.HttpMethod.POST
        
        dom.fetch(s"/api/discussions/$discussionId/stick/claim", init).toFuture
          .flatMap(_.json().toFuture)
          .foreach { response =>
            val data = response.asInstanceOf[js.Dynamic]
            val claimed = data.claimed.asInstanceOf[js.UndefOr[Boolean]].toOption.getOrElse(false)
            
            if claimed then
              // Immediately start recording (skip the countdown)
              stickStatus.set(StickStatus.HeldByMe(""))
              startRecordingFlow(discussionId)
            else
              val err = data.error.asInstanceOf[js.UndefOr[String]].toOption
              err match
                case Some("cooldown") =>
                  val remaining = data.secondsRemaining.asInstanceOf[js.UndefOr[Int]].toOption.getOrElse(0)
                  stickStatus.set(StickStatus.OnCooldown(remaining))
                  recordingState.set(RecordingState.Idle)
                case _ =>
                  errorMessage.set(Some("Someone else claimed the stick first"))
                  recordingState.set(RecordingState.Idle)
          }
      case None =>
        errorMessage.set(Some("Please login first"))

  def claimStick(discussionId: String): Unit =
    authUser.now() match
      case Some(user) =>
        recordingState.set(RecordingState.Claiming)
        errorMessage.set(None)
        
        val init = new dom.RequestInit {}
        init.method = dom.HttpMethod.POST
        
        dom.fetch(s"/api/discussions/$discussionId/stick/claim", init).toFuture
          .flatMap(_.json().toFuture)
          .foreach { response =>
            val data = response.asInstanceOf[js.Dynamic]
            val claimed = data.claimed.asInstanceOf[js.UndefOr[Boolean]].toOption.getOrElse(false)
            
            if claimed then
              val timeout = data.timeoutSeconds.asInstanceOf[js.UndefOr[Int]].toOption.getOrElse(5)
              recordingState.set(RecordingState.Claimed(timeout))
              stickStatus.set(StickStatus.HeldByMe(""))
              startClaimCountdown(discussionId, timeout)
            else
              val err = data.error.asInstanceOf[js.UndefOr[String]].toOption
              err match
                case Some("cooldown") =>
                  val remaining = data.secondsRemaining.asInstanceOf[js.UndefOr[Int]].toOption.getOrElse(0)
                  stickStatus.set(StickStatus.OnCooldown(remaining))
                  recordingState.set(RecordingState.Idle)
                case _ =>
                  errorMessage.set(Some("Someone else claimed the stick first"))
                  recordingState.set(RecordingState.Idle)
          }
      case None =>
        errorMessage.set(Some("Please login first"))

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
    
    authUser.now() match
      case Some(user) =>
        val init = new dom.RequestInit {}
        init.method = dom.HttpMethod.POST
        
        dom.fetch(s"/api/discussions/$discussionId/stick/start", init).toFuture
          .flatMap(_.json().toFuture)
          .foreach { response =>
            val data = response.asInstanceOf[js.Dynamic]
            val recording = data.recording.asInstanceOf[js.UndefOr[Boolean]].toOption.getOrElse(false)
            
            if recording then
              // Now request mic and start
              val mediaConstraints = js.Dynamic.literal(audio = true)
              dom.window.navigator.mediaDevices
                .getUserMedia(mediaConstraints.asInstanceOf[dom.MediaStreamConstraints])
                .toFuture
                .foreach(startRecording)
            else
              errorMessage.set(Some("Failed to start recording - claim may have expired"))
              recordingState.set(RecordingState.Idle)
          }
      case None =>
        errorMessage.set(Some("Please login first"))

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
                errorMessage.set(Some(s"Upload failed: ${response.status} - $errorText"))
                recordingState.set(RecordingState.Recorded)
              }
          }
          .recover { case e: Throwable =>
            errorMessage.set(Some(s"Upload error: ${e.getMessage}"))
            recordingState.set(RecordingState.Recorded)
          }
      case (None, _) =>
        errorMessage.set(Some("No recording to submit"))
      case (_, None) =>
        errorMessage.set(Some("Please login first"))
