package co.wtf.openspaces.components.discussions

import com.billding.platform.client.{Burst, Button, Dialog, EditInPlace, Pill, SwipeCard}
import com.jamesward.tailwind4s.tw

import animus.*
import com.raquo.laminar.api.L.{*, given}

import co.wtf.openspaces.{Person, Topic, TopicId}
import co.wtf.openspaces.discussions.VotePosition
import co.wtf.openspaces.discussions.Discussion
import co.wtf.openspaces.discussions.DiscussionAction
import co.wtf.openspaces.discussions.Feedback
import co.wtf.openspaces.AppState
import co.wtf.openspaces.*
import co.wtf.openspaces.components.{EntityCard, SlackThread}
import io.laminext.websocket.*
import neotype.unwrap

/** Topic card component showing a discussion with vote state and inline editing.
  *
  * Extracted from FrontEnd.scala for better code organization.
  */
object TopicCard:
  /** @param compact When true (schedule view), hides room/time info for tighter vertical spacing.
    *                When false (topics view, default), shows room/time slot.
    */
  def apply(
    name: StrictSignal[Person],
    topicUpdates: DiscussionAction => Unit,
    signal: Signal[Option[Discussion]],
    isAdmin: Signal[Boolean],
    connectionStatus: ConnectionStatusUI,
    transition: Option[Transition] = None,
    enableSwipe: Boolean = true,
    compact: Boolean = false,
  ): Signal[HtmlElement] =
    Signal.combine(signal, isAdmin).map {
      case (Some(topic), admin) =>
        val votes = topic.votes
        val pendingFacilitatorLeave = Var(false)

        def ifReady(act: => Unit): Unit =
          if connectionStatus.checkReady() then act
          else connectionStatus.reportError("Syncing latest topics. Please wait a moment.")

        def sendVote(position: VotePosition): Unit =
          ifReady(topicUpdates(DiscussionAction.Vote(topic.id, Feedback(name.now(), position))))

        def handleSwipeVote(position: VotePosition): Unit =
          val currentUser = name.now()
          val requiresConfirmation =
            position == VotePosition.NotInterested && topic.isFacilitator(currentUser)
          if requiresConfirmation then
            pendingFacilitatorLeave.set(true)
          else
            sendVote(position)

        def cancelFacilitatorLeave(): Unit =
          pendingFacilitatorLeave.set(false)

        def confirmFacilitatorLeave(): Unit =
          pendingFacilitatorLeave.set(false)
          sendVote(VotePosition.NotInterested)

        def rename(to: String): Unit =
          ifReady(Topic.make(to).foreach(valid => topicUpdates(DiscussionAction.Rename(topic.id, valid, name.now()))))

        // Only for admins: whether the scheduler may move it.
        val lock = Button.quiet(
          title := (
            if topic.roomSlot.isEmpty then "Schedule topic first to lock its timeslot"
            else if topic.lockedTimeslot then "Unlock timeslot for auto-scheduling"
            else "Lock timeslot from auto-scheduling"
          ),
          cls := tw"no-underline! disabled:opacity-40",
          disabled := topic.roomSlot.isEmpty,
          onClick.stopPropagation --> (_ =>
            ifReady(topicUpdates(DiscussionAction.SetLockedTimeslot(topic.id, topic.lockedTimeslot, !topic.lockedTimeslot, name.now())))
          ),
          if topic.lockedTimeslot then "🔒" else "🔓",
        )

        val swipeableContent = EntityCard(
          key = s"topic-${topic.id.unwrap}",
          interested = topic.interestedParties.find(_.voter == name.now()).map(_.position == VotePosition.Interested),
          people = topic.interestedParties
            .filter(_.position == VotePosition.Interested)
            .toList
            .sortBy(_.firstVotedAtEpochMs.getOrElse(Long.MaxValue))
            .map(_.voter),
          name = if topic.facilitator == name.now() then EditInPlace(topic.topicName, "Edit title")(rename) else div(topic.topicName),
          countFirst = false, // so nobody is swayed
          details = Option.unless(compact)(Pill(topic.roomSlot.fold("Unscheduled")(_.displayString))).toList,
          actions = Option.when(admin)(lock).toList ++
            topic.slackThreadUrl.map(url => SlackThread(Some(url), _.discussions.get(topic.id.unwrap.toString))),
          transition = transition,
          left = Option.when(enableSwipe)(SwipeCard.Side("✗", () => handleSwipeVote(VotePosition.NotInterested))),
          right = Option.when(enableSwipe)(SwipeCard.Side("♥", () => handleSwipeVote(VotePosition.Interested))),
          mods = List(Burst(AppState.celebratingTopics.signal.map(_.get(topic.id).map {
            case VotePosition.Interested    => Burst.Warm
            case VotePosition.NotInterested => Burst.Grey
          }))),
        )

        div(
          swipeableContent,
          child <-- pendingFacilitatorLeave.signal.map {
            case true =>
              val currentUser = name.now()
              val wouldDelete = topic.wouldBeDeletedIfFacilitatorLeaves(currentUser)
              val nextFacilitator = topic.nextFacilitator.map(_.unwrap).getOrElse("someone else")
              val title =
                if wouldDelete then s"Delete '${topic.topicName}'?"
                else s"Leave '${topic.topicName}'?"
              val warningText =
                if wouldDelete then
                  "This topic will be deleted since no one else is interested."
                else
                  s"You'll hand facilitation to $nextFacilitator."
              val confirmText =
                if wouldDelete then "Delete Topic"
                else "Transfer & Leave"

              Dialog(
                title = title,
                message = warningText,
                no = "Cancel",
                yes = confirmText,
                danger = wouldDelete,
                onNo = () => cancelFacilitatorLeave(),
                onYes = () => confirmFacilitatorLeave(),
              )
            case false =>
              emptyNode
          },
        )

      case (None, _) =>
        div("nothing")
    }

/** Subview showing a list of topic cards with animation support.
  */
object DiscussionSubview:
  def apply(
    topicsOfInterest: Signal[List[Discussion]],
    votePosition: Option[VotePosition],
    name: StrictSignal[Person],
    isAdmin: Signal[Boolean],
    topicUpdates: DiscussionAction => Unit,
    connectionStatus: ConnectionStatusUI,
    firstUnjudgedId: Signal[Option[TopicId]] = Signal.fromValue(None),
    showSwipeHint: Signal[Boolean] = Signal.fromValue(false),
  ): HtmlElement =
    div(
      cls := "TopicsContainer",
      cls := tw"grid gap-3",
      children <--
        topicsOfInterest
          .splitTransition(_.id)(
            (
              index: TopicId,
              topic: Discussion,
              signal: Signal[Discussion],
              transition: Transition,
            ) =>
              // Check if this is the first unjudged card (for wiggle hint)
              val isFirstUnjudged = firstUnjudgedId.map(_.contains(topic.id))
              val shouldWiggle = isFirstUnjudged.combineWith(showSwipeHint).map {
                case (first, hint) => first && hint
              }

              div(
                // Apply wiggle class to the wrapper when needed
                SwipeCard.hint(shouldWiggle),
                child <-- TopicCard(
                  name,
                  topicUpdates,
                  signal.map(Some(_)),
                  isAdmin,
                  connectionStatus,
                  Some(transition),
                ),
              ),
          ),
    )
