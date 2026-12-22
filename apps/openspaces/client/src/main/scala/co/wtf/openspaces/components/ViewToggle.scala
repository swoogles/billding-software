package co.wtf.openspaces.components

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import co.wtf.openspaces.AppState
import co.wtf.openspaces.components.schedule.ScheduleJump

/** The bottom tabs (platform/client's BottomTabs): Topics and Activities with a badge for what
  * you haven't judged yet, the Create button, Hack, and Schedule (which jumps to now).
  */
object ViewToggle:
  
  def apply(
    currentView: Var[AppView],
    adminModeEnabled: Signal[Boolean],
  ) =
    val unjudgedTopicCount = AppState.unjudgedTopicCount
    val unjudgedActivityCount = AppState.unjudgedActivityCount
    val discussionState = AppState.discussionState
    val activityState = AppState.activityState

    def jumpToNow(): Unit =
      // Switch to schedule view if not there, then scroll to now
      if currentView.now() != AppView.Schedule then
        AppState.navigateTo(AppView.Schedule)
        // Small delay to let view render before scrolling
        dom.window.setTimeout(
          () => ScheduleJump.toNow(
            discussionState.now(),
            activityState.now().activities.values.toList
          ),
          100
        )
      else
        ScheduleJump.toNow(
          discussionState.now(),
          activityState.now().activities.values.toList
        )

    import com.billding.platform.client.BottomTabs
    def tab(view: AppView, icon: String, label: String, badge: Signal[Int], onTap: () => Unit) =
      BottomTabs.Tab(label, icon, currentView.signal.map(_ == view), onTap, badge)

    // Topics | Activities | + | Hack | Schedule, as the shared bottom tabs (platform/client).
    BottomTabs(
      tab(AppView.Topics, "💬", "Topics", unjudgedTopicCount, () => AppState.navigateTo(AppView.Topics)),
      tab(AppView.LightningTalks, "🎤", "Activities", unjudgedActivityCount, () => AppState.navigateTo(AppView.LightningTalks)),
      // Create a topic, activity, talk or project
      BottomTabs.Action("Create", "+", () => AppState.openCreateSheet()),
      tab(AppView.Hackathon, "🛠", "Hack", Val(0), () => AppState.navigateTo(AppView.Hackathon)),
      tab(AppView.Schedule, "📅", "Schedule", Val(0), () => jumpToNow()),
    )
