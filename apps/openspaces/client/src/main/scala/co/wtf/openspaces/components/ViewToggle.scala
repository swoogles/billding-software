package co.wtf.openspaces.components

import com.raquo.laminar.api.L.{*, given}
import com.jamesward.tailwind4s.tw
import org.scalajs.dom
import scala.scalajs.js
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

import co.wtf.openspaces.{AppState, SvgIcon, GlyphiconUtils}
import co.wtf.openspaces.discussions.DiscussionState
import co.wtf.openspaces.activities.{Activity, ActivityState}

/** Unified bottom navigation bar.
  * Fixed to bottom of screen with:
  * - Action buttons (Jump to Now, Add Activity)
  * - Navigation tabs (Topics, Activities, Hack, Schedule, Admin)
  * - Badge on Topics tab for unvoted count
  */
object ViewToggle:
  
  /** Generate a unique slot ID for scrolling (discussion slots). */
  private def slotId(startTime: LocalDateTime): String =
    val formatter = DateTimeFormatter.ofPattern("yyyy-MM-dd-HH-mm")
    s"slot-${startTime.format(formatter)}"

  /** Generate a unique activity ID for scrolling. */
  private def activitySlotId(eventTime: LocalDateTime): String =
    val formatter = DateTimeFormatter.ofPattern("yyyy-MM-dd-HH-mm")
    s"activity-${eventTime.format(formatter)}"

  /** Find the next upcoming rendered item (discussion slot or activity). */
  private def findNextUpcomingId(state: DiscussionState, activities: List[Activity]): Option[String] =
    val now = LocalDateTime.now()
    
    val nextSlot: Option[(LocalDateTime, String)] = state.slots
      .flatMap(_.slots)
      .collect {
        case slot if slot.time.endTime.isAfter(now) =>
            (slot.time.startTime, slotId(slot.time.startTime))
      }
      .sortBy(_._1)
      .headOption
    
    // Find next activity (by event time)
    val nextActivity: Option[(LocalDateTime, String)] = activities
      .filter(_.eventTime.isAfter(now))
      .sortBy(_.eventTime)
      .headOption
      .map(a => (a.eventTime, activitySlotId(a.eventTime)))
    
    // Return whichever comes first
    (nextSlot, nextActivity) match
      case (Some((slotTime, slotDomId)), Some((actTime, actDomId))) =>
        if actTime.isBefore(slotTime) then Some(actDomId) else Some(slotDomId)
      case (Some((_, id)), None) => Some(id)
      case (None, Some((_, id))) => Some(id)
      case (None, None) => None

  /** Find the first rendered item in schedule order (discussion slot or activity). */
  private def findFirstRenderedId(state: DiscussionState, activities: List[Activity]): Option[String] =
    val firstRenderedSlot: Option[(LocalDateTime, String)] = state.slots
      .flatMap(_.slots)
      .collect {
        case slot => (slot.time.startTime, slotId(slot.time.startTime))
      }
      .sortBy(_._1)
      .headOption

    val firstActivity: Option[(LocalDateTime, String)] = activities
      .sortBy(_.eventTime)
      .headOption
      .map(a => (a.eventTime, activitySlotId(a.eventTime)))

    (firstRenderedSlot, firstActivity) match
      case (Some((slotTime, slotDomId)), Some((actTime, actDomId))) =>
        if actTime.isBefore(slotTime) then Some(actDomId) else Some(slotDomId)
      case (Some((_, id)), None) => Some(id)
      case (None, Some((_, id))) => Some(id)
      case (None, None) => None

  /** Scroll to a specific element by ID */
  private def scrollToElement(targetId: String): Unit =
    Option(dom.document.getElementById(targetId)).foreach { element =>
      element.asInstanceOf[js.Dynamic].scrollIntoView(
        js.Dynamic.literal(behavior = "smooth", block = "center")
      )
    }

  /** Scroll to the next upcoming schedule item */
  def scrollToNextItem(state: DiscussionState, activities: List[Activity]): Unit =
    findNextUpcomingId(state, activities)
      .orElse(findFirstRenderedId(state, activities))
      .foreach(scrollToElement)

  /** Scroll to a specific activity by its event time */
  def scrollToActivity(eventTime: LocalDateTime): Unit =
    scrollToElement(activitySlotId(eventTime))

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
          () => scrollToNextItem(
            discussionState.now(),
            activityState.now().activities.values.toList
          ),
          100
        )
      else
        scrollToNextItem(
          discussionState.now(),
          activityState.now().activities.values.toList
        )

    def tab(
      view: AppView,
      icon: String,
      label: String,
      badge: Option[Signal[Int]],
      onTap: () => Unit,
    ) =
      val active = currentView.signal.map(_ == view)
      button(
        cls := "BottomNav-tab",
        cls := tw"flex min-w-0 flex-1 flex-col items-center gap-0.5 py-1 text-[11px] font-medium transition-colors",
        cls <-- active.map(if _ then "BottomNav-tab--active " + tw"font-semibold text-night-900" else tw"text-night-500"),
        aria.current <-- active.map(if _ then "page" else "false"),
        onClick --> Observer(_ => onTap()),
        span(
          cls := "BottomNav-iconWrapper",
          cls := tw"relative grid h-8 w-14 place-items-center rounded-full transition-colors",
          cls <-- active.map(if _ then tw"bg-sunrise-100" else ""),
          span(cls := "BottomNav-icon", cls := tw"text-xl leading-none", icon),
          badge.map { count =>
            child.maybe <-- count.map { n =>
              Option.when(n > 0)(
                span(
                  cls := "BottomNav-badge",
                  cls := tw"absolute -top-1 right-1 grid h-[18px] min-w-[18px] place-items-center rounded-full bg-red-500 px-1 text-[10px] font-bold text-white ring-2 ring-white",
                  if n > 99 then "99+" else n.toString,
                )
              )
            }
          },
        ),
        span(cls := "BottomNav-label", cls := tw"max-w-full truncate", label),
      )

    navTag(
      cls := "BottomNav",
      cls := tw"fixed inset-x-0 bottom-0 z-50 border-t border-night-100 bg-white/95 pb-[env(safe-area-inset-bottom)] backdrop-blur",
      div(
        cls := tw"mx-auto flex max-w-[420px] items-center px-1 pt-1.5 pb-1.5",
        // Topics | Activities | + | Hack | Schedule
        tab(AppView.Topics, "💬", "Topics", Some(unjudgedTopicCount), () => AppState.navigateTo(AppView.Topics)),
        tab(AppView.LightningTalks, "🎤", "Activities", Some(unjudgedActivityCount), () => AppState.navigateTo(AppView.LightningTalks)),
        // Create a topic, activity, talk or project
        button(
          cls := "BottomNav-tab BottomNav-tab--create",
          cls := tw"flex flex-none flex-col items-center px-2",
          aria.label := "Create",
          onClick --> Observer(_ => AppState.openCreateSheet()),
          span(
            cls := "BottomNav-icon BottomNav-icon--create",
            cls := tw"-mt-6 grid size-14 place-items-center rounded-full bg-sunrise-500 text-3xl leading-none font-light text-white shadow-lg shadow-sunrise-500/40 ring-4 ring-white transition active:scale-95",
            "+",
          ),
        ),
        tab(AppView.Hackathon, "🛠", "Hack", None, () => AppState.navigateTo(AppView.Hackathon)),
        tab(AppView.Schedule, "📅", "Schedule", None, () => jumpToNow()),
      ),
    )
