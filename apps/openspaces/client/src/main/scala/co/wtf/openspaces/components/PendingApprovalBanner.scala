package co.wtf.openspaces.components

import com.raquo.laminar.api.L.{*, given}
import co.wtf.openspaces.AppState

/** For people signed in but not approved yet: a note under the bar (platform.css's .note) saying
  * what they can do meanwhile. In the page's flow, so it never covers the bar or the first card.
  */
object PendingApprovalBanner:
  def apply(): HtmlElement =
    div(
      cls := "note PendingApprovalBanner",
      role := "status",
      display <-- AppState.authStatusLoaded.signal.combineWith(AppState.isAuthorized.signal).map {
        case (loaded, authorized) => if loaded && !authorized then "block" else "none"
      },
      strong("Waiting for access. "),
      "Your request is with the organizers. Until they let you in you can see the schedule and discussions, but proposing, voting and signing up wait.",
    )
