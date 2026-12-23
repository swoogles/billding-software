package co.wtf.openspaces

import com.billding.platform.client.{Alert, Button}
import com.jamesward.tailwind4s.tw
import com.billding.platform.client.Heartbeat
import com.raquo.laminar.api.L.*
import com.raquo.laminar.nodes.ReactiveElement
import io.laminext.websocket.WebSocket
import org.scalajs.dom

import scala.concurrent.{ExecutionContext, Future}
import scala.util.{Failure, Success, Try}

/** Represents the WebSocket connection state with all relevant context.
  *
  * This is a client-side only type that provides type-safe access to
  * connection state information for UI rendering.
  */
enum ConnectionState:
  /** Connected and ready to send/receive messages */
  case Connected

  /** Attempting to establish connection */
  case Connecting

  /** Disconnected, but will automatically retry */
  case Reconnecting(attempt: Int, maxAttempts: Int)

  /** The quick retries ran out; it keeps trying on its own, waiting longer each time (up to 30 s),
    * and at once when the page is shown again or the network returns.
    */
  case Waiting

  /** Disconnected with no automatic retry (exhausted retries or manual disconnect) */
  case Disconnected

  /** Device is offline (no network connectivity) */
  case Offline

  /** Human-readable status message */
  def message: String = this match
    case Connected                    => "Connected"
    case Connecting                   => "Connecting..."
    case Reconnecting(attempt, max)   => s"Reconnecting (attempt $attempt/$max)..."
    case Waiting                      => "Reconnecting…"
    case Disconnected                 => "Disconnected"
    case Offline                      => "No internet connection"

  /** Whether the connection is in a healthy state */
  def isHealthy: Boolean = this == Connected

  /** Whether we should show a prominent warning banner */
  def shouldShowBanner: Boolean = this match
    case Connected  => false
    case Connecting => false  // Brief connecting state doesn't need banner
    case _          => true

/** Tracks whether state sync is in progress.
  * Used to show UI feedback during reconnection sync.
  */
enum SyncState:
  case Idle
  case Syncing
  case Synced
  case Error(errorMsg: String)

  /** Human-readable status message */
  def message: String = this match
    case Idle              => ""
    case Syncing           => "Syncing data..."
    case Synced            => ""
    case Error(msg)        => s"Sync failed: $msg"

  /** Whether sync is in progress */
  def isSyncing: Boolean = this == Syncing

trait ConnectionStatusUI:
  val userErrorSignal: Signal[Option[String]]

  def reportError(message: String): Unit
  def clearError(): Unit
  def checkReady(): Boolean
  
  /** Execute action only if ready, otherwise report error.
    * Returns true if action was executed.
    */
  def withReady(blockedMessage: String)(action: => Unit): Boolean =
    if checkReady() then
      clearError()
      action
      true
    else
      reportError(blockedMessage)
      false

trait ConnectionStatusCoordinator extends ConnectionStatusUI:
  val syncState: Var[SyncState]
  val connectionEnabled: Var[Boolean]
  val closeObserver: Observer[(dom.WebSocket, Boolean)]
  val connectedObserver: Observer[dom.WebSocket]
  val state: Signal[ConnectionState]
  val syncMessage: Signal[String]

  def recordMessageReceived(): Unit
  def recordBeat(): Unit
  def setConnected(connected: Boolean): Unit
  def onSync(operation: => Future[Unit]): Unit
  def triggerSync(): Unit
  def markStateSynchronized(): Unit
  def forceReconnect(): Unit
  def withErrorHandling[T](
    operation: => Future[T],
    errorPrefix: String = "Operation failed",
  ): Future[Option[T]]
  def bind[El <: ReactiveElement.Base]: Binder[El]
  def checkReady(): Boolean

/** Centralized manager for WebSocket connection state, sync, and error handling.
  *
  * This consolidates all reconnect/sync logic into one place:
  * - Tracks connection state (connected/connecting/reconnecting/offline)
  * - Manages sync state with automatic retries
  * - Handles visibility changes, online/offline events, health checks
  * - Provides error handling wrappers for async operations
  * - Coordinates forced reconnects
  *
  * @param ws
  *   The laminext WebSocket instance to monitor
  * @param maxReconnectRetries
  *   Maximum number of reconnection attempts (should match WebSocket config)
  * @param maxSyncRetries
  *   Maximum number of sync retry attempts
  */
class ConnectionStatusManager[Receive, Send](
  ws: WebSocket[Receive, Send],
  maxReconnectRetries: Int = 10,
  maxSyncRetries: Int = 3,
  syncAckTimeoutMs: Int = 5000,
)(using ec: ExecutionContext)
    extends ConnectionStatusCoordinator:
  
  // ============================================
  // Connection State
  // ============================================
  
  private val reconnectAttemptVar: Var[Int] = Var(0)
  private val isOnlineVar: Var[Boolean] = Var(dom.window.navigator.onLine)
  private val isConnectedVar: Var[Boolean] = Var(false)
  private var openSocket: Option[dom.WebSocket] = None

  // After the WebSocket's own quick retries run out, it keeps trying (platform/client's
  // Reconnect): a fresh connection after 2 s, 4 s, 8 s… up to 30 s, each with its own quick
  // retries, and at once when the page is shown again or the network returns.
  private val reconnect =
    com.billding.platform.client.Reconnect(() => if !isConnectedVar.now() then forceReconnect(), firstMs = 2000)
  
  // ============================================
  // Sync State
  // ============================================
  
  val syncState: Var[SyncState] = Var(SyncState.Idle)
  private var currentSyncAttempt: Int = 0
  private var awaitingStateReplace: Boolean = false
  private var syncAckTimeoutHandle: Option[Int] = None
  private var syncRetryTimeoutHandle: Option[Int] = None
  private var syncRunId: Long = 0L
  
  // ============================================
  // Reconnect Control
  // ============================================
  
  /** Controls whether the WebSocket should be connected.
    * Toggle off then on to force reconnection with fresh state.
    */
  val connectionEnabled: Var[Boolean] = Var(true)
  
  // ============================================
  // Error Handling
  // ============================================
  
  /** Observable for user-visible errors (validation failures, action rejections, etc.) */
  val userError: Var[Option[String]] = Var(None)
  val userErrorSignal: Signal[Option[String]] = userError.signal
  
  /** Report a user-visible error that should be shown in the ErrorBanner */
  def reportError(message: String): Unit =
    userError.set(Some(message))
  
  /** Clear any displayed error */
  def clearError(): Unit =
    userError.set(None)
  
  // ============================================
  // Visibility & Health Tracking
  // ============================================
  
  // Every app's check for a connection that died silently: the server's KeepAliveMessage is the beat.
  private val heartbeat = Heartbeat { () =>
    println("Nothing from the server for a while - replacing the connection")
    forceReconnect()
  }

  /** Record that a message was received (call this from received handler) */
  def recordMessageReceived(): Unit =
    heartbeat.heard()

  /** The server's regular KeepAliveMessage arrived. */
  def recordBeat(): Unit =
    heartbeat.beat()

  /** Update tracked connection state - call from connected/closed observers */
  def setConnected(connected: Boolean): Unit =
    isConnectedVar.set(connected)
    if !connected then
      invalidateSyncRun()
      syncState.set(SyncState.Idle)
      currentSyncAttempt = 0
  
  /** Whether the WebSocket is currently connected */
  def isConnected: Boolean = isConnectedVar.now()
  
  // ============================================
  // Sync Operations
  // ============================================
  
  private var syncOperation: Option[() => Future[Unit]] = None
  
  /** Register the sync operation to be called on connect/reconnect.
    * This should fetch auth ticket and send to server.
    */
  def onSync(operation: => Future[Unit]): Unit =
    syncOperation = Some(() => operation)
  
  /** Trigger a sync operation with automatic retry on failure.
    * Safe to call multiple times - will skip if already syncing.
    */
  def triggerSync(): Unit =
    if syncState.now() == SyncState.Syncing || awaitingStateReplace then
      println("Sync already in progress, skipping")
      return
    
    if !isConnectedVar.now() then
      println("WebSocket not connected, waiting for connection...")
      syncState.set(SyncState.Error("Waiting for connection"))
      return
    
    syncOperation match
      case Some(op) =>
        invalidateSyncRun()
        executeSyncWithRetry(op, 0, syncRunId)
      case None => println("No sync operation registered")
  
  private def executeSyncWithRetry(
    operation: () => Future[Unit],
    attempt: Int,
    runId: Long,
  ): Unit =
    if runId != syncRunId then
      return

    currentSyncAttempt = attempt
    val retryDelayMs = 2000 * math.pow(2, attempt).toInt // Exponential backoff: 2s, 4s, 8s
    clearSyncWaitState()
    syncState.set(SyncState.Syncing)
    
    println(s"Triggering state sync (attempt ${attempt + 1}/$maxSyncRetries)...")
    
    // Wrap the operation in a try-catch to handle any synchronous exceptions
    val futureResult = Try(operation()) match
      case Success(future) => future
      case Failure(ex) => Future.failed(ex)
    
    futureResult.onComplete {
      case Success(_) =>
        if runId != syncRunId then
          return
        // Verify still connected and still waiting on sync.
        // If a very fast StateReplace already arrived, syncState may already be Synced.
        if isConnectedVar.now() && syncState.now() == SyncState.Syncing then
          awaitingStateReplace = true
          syncAckTimeoutHandle = Some(
            dom.window.setTimeout(
              () =>
                if runId == syncRunId && awaitingStateReplace && syncState.now() == SyncState.Syncing then
                  handleSyncFailure("Timed out waiting for server snapshot", attempt, retryDelayMs, runId),
              syncAckTimeoutMs,
            ),
          )
        else if !isConnectedVar.now() then
          handleSyncFailure("Connection lost during sync", attempt, retryDelayMs, runId)
        else
          // Sync may already be marked as Synced by an early StateReplace.
          ()
          
      case Failure(ex) =>
        if runId == syncRunId then
          handleSyncFailure(ex.getMessage, attempt, retryDelayMs, runId)
    }
  
  private def handleSyncFailure(
    errorMsg: String,
    attempt: Int,
    retryDelayMs: Int,
    runId: Long,
  ): Unit =
    if runId != syncRunId then
      return

    println(s"Sync failed: $errorMsg")
    clearSyncWaitState()
    if attempt + 1 < maxSyncRetries then
      println(s"Retrying sync in ${retryDelayMs}ms...")
      syncState.set(SyncState.Error(s"Retrying... (${attempt + 1}/$maxSyncRetries)"))
      syncRetryTimeoutHandle = Some(dom.window.setTimeout(
        () =>
          if runId == syncRunId then
            syncOperation.foreach(op => executeSyncWithRetry(op, attempt + 1, runId)),
        retryDelayMs
      ))
    else
      println("Max sync retries reached, giving up")
      syncState.set(SyncState.Error(errorMsg))
      currentSyncAttempt = 0

  /** Mark sync as complete once a fresh StateReplace snapshot is received. */
  def markStateSynchronized(): Unit =
    if isConnectedVar.now() && syncState.now() != SyncState.Synced then
      clearSyncWaitState()
      syncState.set(SyncState.Synced)
      currentSyncAttempt = 0

  private def clearSyncWaitState(): Unit =
    awaitingStateReplace = false
    syncAckTimeoutHandle.foreach(dom.window.clearTimeout)
    syncAckTimeoutHandle = None
    syncRetryTimeoutHandle.foreach(dom.window.clearTimeout)
    syncRetryTimeoutHandle = None

  private def invalidateSyncRun(): Unit =
    syncRunId = syncRunId + 1
    clearSyncWaitState()
  
  // ============================================
  // Reconnect Operations
  // ============================================
  
  /** Force a full reconnection by toggling the WebSocket off and on.
    * This resets all retry counters and triggers a fresh sync.
    */
  def forceReconnect(): Unit =
    println("Force reconnecting WebSocket...")
    heartbeat.closed()
    // A dead socket's close event can come minutes after the next one opened, and would then look
    // like that one dropping (and start another beside it): so it's let go of, unheard, now.
    openSocket.foreach { old =>
      old.onclose = null
      old.onmessage = null
      old.close()
    }
    openSocket = None
    setConnected(false)
    reconnectAttemptVar.set(0)
    connectionEnabled.set(false)
    val _ = dom.window.setTimeout(() => { heartbeat.opening(); connectionEnabled.set(true) }, 100)
  
  // ============================================
  // Event Handlers
  // ============================================
  
  private val onlineHandler: scalajs.js.Function1[dom.Event, Unit] = _ =>
    isOnlineVar.set(true)
    println("Network online - triggering reconnect")
    forceReconnect()
    
  private val offlineHandler: scalajs.js.Function1[dom.Event, Unit] = _ =>
    isOnlineVar.set(false)
  
  private val pageshowHandler: scalajs.js.Function1[dom.PageTransitionEvent, Unit] = event =>
    if event.persisted then
      println("Page restored from bfcache - triggering reconnect")
      forceReconnect()
  
  // ============================================
  // Async Operation Wrapper
  // ============================================
  
  /** Execute an async operation with error handling.
    * Catches exceptions and reports them to userError.
    * Returns None if operation failed, Some(result) on success.
    */
  def withErrorHandling[T](
    operation: => Future[T],
    errorPrefix: String = "Operation failed",
  ): Future[Option[T]] =
    val futureResult = Try(operation) match
      case Success(future) => future
      case Failure(ex) => Future.failed(ex)
    
    futureResult.map(Some(_)).recover { case ex =>
      val message = s"$errorPrefix: ${ex.getMessage}"
      println(message)
      reportError(message)
      None
    }
  
  /** Execute an async operation with retry on failure.
    * Does not report to userError - use for background operations.
    */
  def withRetry[T](
    operation: => Future[T],
    maxRetries: Int = 3,
    onFailure: String => Unit = _ => (),
  ): Future[T] =
    def attempt(remaining: Int, lastError: Option[Throwable]): Future[T] =
      if remaining <= 0 then
        Future.failed(lastError.getOrElse(new Exception("Max retries exceeded")))
      else
        val futureResult = Try(operation) match
          case Success(future) => future
          case Failure(ex) => Future.failed(ex)
        
        futureResult.recoverWith { case ex =>
          val delayMs = 2000 * math.pow(2, maxRetries - remaining).toInt
          println(s"Operation failed, retrying in ${delayMs}ms: ${ex.getMessage}")
          onFailure(ex.getMessage)
          
          val promise = scala.concurrent.Promise[T]()
          val _ = dom.window.setTimeout(
            () => attempt(remaining - 1, Some(ex)).onComplete(promise.complete),
            delayMs
          )
          promise.future
        }
    
    attempt(maxRetries, None)

  // ============================================
  // Lifecycle Binders
  // ============================================
  
  /** Binder to attach event listeners to the DOM lifecycle.
    * Note: Connection state (isConnectedVar) is updated via closeObserver/connectedObserver
    * which are bound in FrontEnd. This binder handles browser events only.
    */
  def bind[El <: ReactiveElement.Base]: Binder[El] =
    (element: El) =>
      ReactiveElement.bindSubscriptionUnsafe(element) { ctx =>
        dom.window.addEventListener("online", onlineHandler)
        dom.window.addEventListener("offline", offlineHandler)
        dom.window.addEventListener("pageshow", pageshowHandler)
        new com.raquo.airstream.ownership.Subscription(
          ctx.owner,
          cleanup = () => {
            dom.window.removeEventListener("online", onlineHandler)
            dom.window.removeEventListener("offline", offlineHandler)
            dom.window.removeEventListener("pageshow", pageshowHandler)
            heartbeat.closed()
          }
        )
      }

  /** Observer to handle WebSocket close events */
  val closeObserver: Observer[(dom.WebSocket, Boolean)] = Observer {
    case (_, willReconnect) =>
      openSocket = None
      heartbeat.closed()
      setConnected(false)
      if willReconnect then
        reconnectAttemptVar.update(_ + 1)
      else
        reconnectAttemptVar.set(0)
        // The quick retries ran out (not our own off-and-on in forceReconnect): keep trying.
        if connectionEnabled.now() then reconnect.dropped()
  }

  /** Observer to handle successful connection */
  val connectedObserver: Observer[dom.WebSocket] = Observer { socket =>
    openSocket = Some(socket)
    setConnected(true)
    heartbeat.opened()
    reconnectAttemptVar.set(0)
    reconnect.connected()
  }

  // ============================================
  // Reactive Signals
  // ============================================
  
  /** Reactive signal representing the current connection state */
  val state: Signal[ConnectionState] =
    Signal.combine(
      isConnectedVar.signal, // not ws.isConnected: a socket let go of never tells it
      ws.isConnecting,
      isOnlineVar.signal,
      reconnectAttemptVar.signal,
      reconnect.waiting,
    ).map { case (isConnected, isConnecting, isOnline, attempts, waiting) =>
      if isConnected then
        ConnectionState.Connected
      else if isConnecting then
        ConnectionState.Connecting
      else if !isOnline then
        ConnectionState.Offline
      else if attempts > 0 && attempts <= maxReconnectRetries then
        ConnectionState.Reconnecting(attempts, maxReconnectRetries)
      else if waiting then
        ConnectionState.Waiting
      else
        ConnectionState.Disconnected
    }

  /** Signal for whether to show the warning banner */
  val shouldShowBanner: Signal[Boolean] = state.map(_.shouldShowBanner)

  /** Signal for whether the connection is healthy */
  val isHealthy: Signal[Boolean] = state.map(_.isHealthy)
  
  /** Signal for whether the app is ready for user interactions.
    * True when connected AND sync is complete (not idle, syncing, or error).
    * Use this to block/disable interactions during reconnection.
    */
  val isReady: Signal[Boolean] = state.combineWith(syncState.signal).map {
    case (ConnectionState.Connected, SyncState.Synced) => true
    case _ => false
  }
  
  /** Check if app is ready for user interactions (synchronous check).
    * Use this in event handlers where you need an immediate boolean.
    */
  def checkReady(): Boolean =
    isConnectedVar.now() && syncState.now() == SyncState.Synced
  
  /** Combined sync message signal for UI */
  val syncMessage: Signal[String] = syncState.signal.map(_.message)

/** Says so when the connection is down or catching up, with Retry when it won't come back by itself. */
object ConnectionStatusBanner:
  def apply(state: Signal[ConnectionState], syncMessage: Signal[String], onManualReconnect: Observer[Unit]): Modifier[HtmlElement] =
    child.maybe <-- state.combineWith(syncMessage).map { (now, sync) =>
      val message = if now == ConnectionState.Connected then sync else if now.shouldShowBanner then now.message else sync
      Option.when(message.nonEmpty)(
        Alert(
          message,
          Option.when(now == ConnectionState.Disconnected || now == ConnectionState.Waiting)(
            Button.quiet("Retry", onClick.mapToUnit --> onManualReconnect)
          ),
        )
          // Stays under the app bar as the page scrolls.
          .amend(cls := tw"sticky top-[calc(4rem+var(--safe-top))] z-20")
      )
    }
