package co.wtf.openspaces.components.schedule

import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

import co.wtf.openspaces.activities.Activity
import co.wtf.openspaces.discussions.DiscussionState
import com.billding.platform.client.Scroll

/** The ids that time slots and activities have on the schedule, and scrolling to them. */
object ScheduleJump:
  private val inId = DateTimeFormatter.ofPattern("yyyy-MM-dd-HH-mm")

  def slotId(starts: LocalDateTime): String    = s"slot-${starts.format(inId)}"
  def activityId(starts: LocalDateTime): String = s"activity-${starts.format(inId)}"

  /** What's on now or next; once it's all over, the first thing on the schedule. */
  def toNow(state: DiscussionState, activities: List[Activity], now: LocalDateTime = LocalDateTime.now()): Unit =
    val slots = state.slots.flatMap(_.slots).map(_.time)
    def first(items: List[(LocalDateTime, String)]) = items.minByOption(_._1).map(_._2)
    first(
      slots.filter(_.endTime.isAfter(now)).map(t => t.startTime -> slotId(t.startTime)) ++
        activities.map(_.eventTime).filter(_.isAfter(now)).map(t => t -> activityId(t)),
    ).orElse(first(
      slots.map(t => t.startTime -> slotId(t.startTime)) ++ activities.map(_.eventTime).map(t => t -> activityId(t)),
    )).foreach(Scroll.toId(_))

  def toActivity(starts: LocalDateTime): Unit = Scroll.toId(activityId(starts))
