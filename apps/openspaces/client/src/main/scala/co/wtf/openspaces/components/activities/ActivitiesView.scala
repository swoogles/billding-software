package co.wtf.openspaces.components.activities

import com.billding.platform.client.{Actions, Button, Card, Dialog, Field, Pill, SwipeCard}
import com.jamesward.tailwind4s.tw

import animus.*
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import neotype.unwrap
import scala.scalajs.js

import co.wtf.openspaces.*
import co.wtf.openspaces.activities.*
import co.wtf.openspaces.components.{EntityCard, SlackThread, VotingQueueView}
import co.wtf.openspaces.components.VotableInstances.given
import co.wtf.openspaces.components.lightning_talks.LightningTalksView
import co.wtf.openspaces.lighting_talks.*

object ActivitiesView:
  private val displayFormat = DateTimeFormatter.ofPattern("EEE h:mm a")

  def apply(
    lightningTalkState: Var[LightningTalkState],
    activityState: Var[ActivityState],
    name: StrictSignal[Person],
    showAdminControls: Signal[Boolean],
    sendLightningAction: LightningTalkAction => Unit,
    sendActivityAction: ActivityAction => Unit,
    setErrorMsg: Observer[Option[String]],
    connectionStatus: ConnectionStatusUI,
  ): HtmlElement =
    val $activities = activityState.signal.map { state =>
      state.activities.values.toList
    }

    def renderActivityCard(
      activity: Activity,
      signal: Signal[Activity],
      transition: Option[Transition],
    ): HtmlElement =
      ActivityCard(
        activitySignal = signal,
        currentUser = name,
        sendActivityAction = sendActivityAction,
        connectionStatus = connectionStatus,
        setErrorMsg = setErrorMsg,
        displayFormat = displayFormat,
        transition = transition,
      )

    div(
      cls := "ActivitiesView",
      div(
        cls := tw"flex flex-col gap-4 px-3 pt-3",
        // Location sharing map at the top
        LocationMapView(),
        LightningTalksView(
          lightningTalkState = lightningTalkState,
          name = name,
          showAdminControls = showAdminControls,
          sendLightningAction = sendLightningAction,
          setErrorMsg = setErrorMsg,
          connectionStatus = connectionStatus,
        ),
      ),
      VotingQueueView[Activity, ActivityId](
        items = $activities,
        currentUser = name,
        renderCard = renderActivityCard,
        renderViewedCard = renderActivityCard,
        queueTitle = count =>
          if count == 1 then "1 activity needs your feedback!"
          else s"$count activities need your feedback!",
        queueSubtitle = "Swipe right if you're interested, left if not. Vote to reveal the next activity.",
        emptyQueueMessage = "You've seen all activities! Check back later for new ones.",
        viewedTitle = "Viewed Activities",
        showSwipeHint = AppState.showSwipeHint.signal,
      ),
    )

object ActivityCard:
  enum SwipeAction:
    case Interested, NotInterested

  private val dateTimeInputFormat = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")

  /** Reactive version - for VotingQueueView where activity updates via Signal */
  def apply(
    activitySignal: Signal[Activity],
    currentUser: StrictSignal[Person],
    sendActivityAction: ActivityAction => Unit,
    connectionStatus: ConnectionStatusUI,
    setErrorMsg: Observer[Option[String]],
    displayFormat: DateTimeFormatter,
    transition: Option[Transition] = None,
  ): HtmlElement =
    // Wrapper div that reacts to signal changes
    div(
      child <-- activitySignal.map { activity =>
        renderCard(
          activity = activity,
          currentUser = currentUser,
          sendActivityAction = sendActivityAction,
          connectionStatus = connectionStatus,
          setErrorMsg = setErrorMsg,
          displayFormat = displayFormat,
          transition = transition,
        )
      }
    )

  /** Static version - for ScheduleView where activity doesn't need reactive updates */
  def apply(
    activity: Activity,
    currentUser: Person,
    sendActivityAction: ActivityAction => Unit,
    connectionStatus: ConnectionStatusUI,
    setErrorMsg: Observer[Option[String]],
    displayFormat: DateTimeFormatter,
  ): HtmlElement =
    renderCard(
      activity = activity,
      currentUser = Var(currentUser).signal,
      sendActivityAction = sendActivityAction,
      connectionStatus = connectionStatus,
      setErrorMsg = setErrorMsg,
      displayFormat = displayFormat,
      transition = None,
    )

  private def renderCard(
    activity: Activity,
    currentUser: StrictSignal[Person],
    sendActivityAction: ActivityAction => Unit,
    connectionStatus: ConnectionStatusUI,
    setErrorMsg: Observer[Option[String]],
    displayFormat: DateTimeFormatter,
    transition: Option[Transition],
  ): HtmlElement =
    val user = currentUser.now()
    val isInterested = activity.hasMember(user)
    val isOwner = activity.creator == user
    val editing = Var(false)
    val pendingOwnerLeave = Var(false)
    val editDescription = Var(activity.descriptionText)
    val editEventTime = Var(activity.eventTime.format(dateTimeInputFormat))

    def sendInterest(interested: Boolean): Unit =
      if !connectionStatus.checkReady() then
        setErrorMsg.onNext(Some("Reconnecting... please wait and try again."))
      else
        sendActivityAction(ActivityAction.SetInterest(activity.id, user, interested))

    def cancelOwnerLeave(): Unit =
      pendingOwnerLeave.set(false)

    def confirmOwnerLeave(): Unit =
      pendingOwnerLeave.set(false)
      sendInterest(false)

    def saveEdit(): Unit =
      (ActivityDescription.make(editDescription.now().trim), NewActivityForm.parseLocalDateTime(editEventTime.now().trim)) match
        case (Left(error), _) => setErrorMsg.onNext(Some(error))
        case (_, None)        => setErrorMsg.onNext(Some("Please choose a valid date and time"))
        case (Right(description), Some(eventTime)) =>
          if !connectionStatus.checkReady() then setErrorMsg.onNext(Some("Reconnecting... please wait and try again."))
          else
            sendActivityAction(ActivityAction.Update(activity.id, description, eventTime, user))
            editing.set(false)

    val editForm = Card(
      Field("Description", input(typ := "text", controlled(value <-- editDescription.signal, onInput.mapToValue --> editDescription.writer))),
      Field("When", input(
        typ := "datetime-local",
        onFocus.mapToEvent --> (e => NewActivityForm.showNativePicker(e.target.asInstanceOf[dom.html.Input])),
        controlled(value <-- editEventTime.signal, onInput.mapToValue --> editEventTime.writer),
      )),
      Actions(Button.primary("Save", onClick --> (_ => saveEdit())), Button("Cancel", onClick --> (_ => editing.set(false)))),
    )

    def card = EntityCard(
      key = s"activity-${activity.id.unwrap}",
      interested = Option.when(isInterested)(true),
      people = activity.members.map(_.person),
      name = div(activity.descriptionText),
      details = List(Pill(activity.eventTime.format(displayFormat)), span(cls := "hint", cls := tw"m-0!", s"By ${activity.creatorName}")),
      actions = Option.when(isOwner)(
        Button.quiet("✎", title := "Edit activity", onClick.stopPropagation --> (_ => editing.set(true)))
      ).toList ++ activity.slackThreadUrl.map(url => SlackThread(Some(url), _.activities.get(activity.id.unwrap.toString))),
      transition = transition,
      left = Some(SwipeCard.Side("👈", () => if isOwner && isInterested then pendingOwnerLeave.set(true) else sendInterest(false))),
      right = Some(SwipeCard.Side("👉", () => sendInterest(true))),
    )

    div(
      child <-- editing.signal.map(if _ then editForm else card),
      child <-- pendingOwnerLeave.signal.map {
        case true =>
          val wouldDelete = activity.wouldBeDeletedIfLeaves(user)
          val nextOwner = activity.nextOwner.map(_.unwrap).getOrElse("someone else")
          val title =
            if wouldDelete then s"Delete '${activity.descriptionText}'?"
            else s"Leave '${activity.descriptionText}'?"
          val warningText =
            if wouldDelete then
              "This activity will be deleted since no one else is interested."
            else
              s"You'll hand ownership to $nextOwner."
          val confirmText =
            if wouldDelete then "Delete Activity"
            else "Transfer & Leave"

          Dialog(
            title = title,
            message = warningText,
            no = "Cancel",
            yes = confirmText,
            danger = wouldDelete,
            onNo = () => cancelOwnerLeave(),
            onYes = () => confirmOwnerLeave(),
          )
        case false =>
          emptyNode
      },
    )
