package co.wtf.openspaces.components

import com.billding.platform.client.{Button, Section, Sheet, Text}
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}
import neotype.*
import co.wtf.openspaces.{AppState, GitHubAvatar, Person, RoomSlot, Topic}
import co.wtf.openspaces.discussions.{Discussion, DiscussionAction}

/** What the admin schedule grid asks when you tap a slot or a topic: shared bottom sheets. */
private object MenuUi:
  def sheet(title: String, dismiss: Observer[Unit])(content: Modifier[HtmlElement]*): HtmlElement =
    Sheet(title, Val(true), () => dismiss.onNext(()), content*)

  private def about(discussion: Discussion): List[HtmlElement] =
    List(
      GitHubAvatar(discussion.facilitator),
      div(
        strong(discussion.topicName),
        Text.hint(discussion.roomSlot.fold("Unscheduled")(_.displayString)),
      ),
    )

  def topic(discussion: Discussion): HtmlElement =
    div(cls := tw"flex items-center gap-3 py-2", about(discussion))

  /** A topic to pick from a list. */
  def topicChoice(discussion: Discussion)(onTap: => Unit): HtmlElement =
    button(typ := "button", cls := "menu-item", about(discussion), onClick --> (_ => onTap))

/** Swaps the slots of two scheduled topics. */
object Menu:
  def apply(
    selected: Discussion,
    target: Discussion,
    topicUpdates: DiscussionAction => Unit,
    dismiss: Observer[Unit],
  ): HtmlElement =
    MenuUi.sheet("Swap these topics?", dismiss)(
      MenuUi.topic(selected),
      MenuUi.topic(target),
      Button.primary(
        cls := tw"mt-2 w-full",
        "⇅ Swap room slots",
        onClick --> { _ =>
          selected.roomSlot.zip(target.roomSlot).foreach { (from, to) =>
            topicUpdates(DiscussionAction.SwapTopics(selected.id, from, target.id, to, AppState.name.now()))
            dismiss.onNext(())
          }
        },
      ),
    )

/** Fills an open slot: with the picked topic, a new one, or one that has no slot yet. */
object UnscheduledDiscussionsMenu:
  def apply(
    unscheduled: List[Discussion],
    slot: RoomSlot,
    facilitator: StrictSignal[Person],
    topicUpdates: DiscussionAction => Unit,
    dismiss: Observer[Unit],
    setActiveDiscussion: Observer[Discussion],
    picked: Option[Discussion],
  ): HtmlElement =
    val title = Var("")
    val error = Var(Option.empty[String])

    def moveHere(discussion: Discussion): Unit =
      topicUpdates(DiscussionAction.SetRoomSlot(discussion.id, discussion.roomSlot, Some(slot), AppState.name.now()))

    def addNew(): Unit =
      Topic.make(title.now()) match
        case Left(problem) => error.set(Some(problem))
        case Right(_) if facilitator.now().unwrap.trim.length < 2 =>
          error.set(Some("Please enter your name (2+ characters) before adding."))
        case Right(topic) =>
          topicUpdates(DiscussionAction.AddWithRoomSlot(topic, facilitator.now(), slot))
          dismiss.onNext(())

    MenuUi.sheet(slot.displayString, dismiss)(
      picked.filterNot(_.roomSlot.contains(slot)).map(discussion =>
        Section("Move the picked topic here")(
          MenuUi.topicChoice(discussion) { moveHere(discussion); dismiss.onNext(()) },
        )
      ),
      Section("New topic")(
        textArea(
          placeholder := "Describe the discussion to schedule...",
          controlled(value <-- title, onInput.mapToValue --> title),
        ),
        child.maybe <-- error.signal.map(_.map(Text.error(_))),
        Button.primary(cls := tw"mt-2 w-full", "Add it here", onClick --> (_ => addNew())),
      ),
      Section("Topics without a slot")(
        if unscheduled.isEmpty then Text.muted("Every topic has a slot.")
        else
          unscheduled.map(discussion =>
            MenuUi.topicChoice(discussion) {
              moveHere(discussion)
              setActiveDiscussion.onNext(discussion.copy(roomSlot = Some(slot)))
              dismiss.onNext(())
            }
          ),
      ),
    )

/** What can be done with the picked topic. */
object ActiveDiscussionActionMenu:
  def apply(
    discussion: Discussion,
    topicUpdates: DiscussionAction => Unit,
    dismiss: Observer[Unit],
  ): HtmlElement =
    MenuUi.sheet("Picked topic", dismiss)(
      MenuUi.topic(discussion),
      discussion.roomSlot.map(slot =>
        Button(
          cls := tw"mt-2 w-full",
          "Unschedule topic",
          onClick --> { _ =>
            topicUpdates(DiscussionAction.SetRoomSlot(discussion.id, Some(slot), None, AppState.name.now()))
            dismiss.onNext(())
          },
        )
      ),
    )
