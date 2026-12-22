package co.wtf.openspaces.components

import com.billding.platform.client.{Alert, Button}
import com.raquo.laminar.api.L.{*, given}
import co.wtf.openspaces.*
import io.laminext.websocket.*

/** Error banner that displays user-visible errors.
  * Merges local errors with connectionStatus.userError for unified error display.
  */
case class ErrorBanner(
  connectionStatus: ConnectionStatusUI,
  localError: Var[Option[String]] = Var(None)):
  
  /** Set a local error (for validation, etc.) */
  def setError(msg: String): Unit = localError.set(Some(msg))
  
  /** Clear local error */
  def clearError(): Unit = localError.set(None)
  
  /** Observer for setting errors */
  val errorObserver: Observer[Option[String]] = Observer { msg =>
    localError.set(msg)
  }
  
  /** A local error first, or else the connection's. */
  val component: Modifier[HtmlElement] =
    child.maybe <-- localError.signal.combineWith(connectionStatus.userErrorSignal).map { (local, connection) =>
      local.map(_ -> (() => clearError())).orElse(connection.map(_ -> (() => connectionStatus.clearError()))).map { (message, dismiss) =>
        Alert.bad(s"Error: $message", Button.quiet("✕", aria.label := "Dismiss", onClick --> (_ => dismiss())))
      }
    }
