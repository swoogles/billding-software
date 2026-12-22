package co.wtf.openspaces.components

import animus.*
import co.wtf.openspaces.{AppState, Avatars, Person}
import com.billding.platform.client.{Card, SwipeCard, TapOutside}
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}
import neotype.unwrap

/** The card for anything people say yes or no to: a topic, an activity, a hackathon project. A
  * title, a line of details starting with the vote (tap it for who's interested), and small
  * actions on the right.
  */
object EntityCard:

  /** @param key which card this is; one card's list of people is open at a time
    * @param interested what this person said, if anything
    * @param people who's interested
    * @param countFirst whether to show how many before this person has said
    */
  def apply(
    key: String,
    interested: Option[Boolean],
    people: List[Person],
    name: HtmlElement,
    countFirst: Boolean = true,
    details: Seq[Modifier[HtmlElement]] = Nil,
    actions: Seq[Modifier[HtmlElement]] = Nil,
    transition: Option[Transition] = None,
    left: Option[SwipeCard.Side] = None,
    right: Option[SwipeCard.Side] = None,
    mods: Seq[Modifier[HtmlElement]] = Nil,
  ): HtmlElement =
    val open = AppState.openPeople.signal.map(_.contains(key))

    val votes = Option.when(interested.nonEmpty || (countFirst && people.nonEmpty)) {
      button(
        typ := "button", cls := "chip", title := "Who's interested",
        aria.expanded <-- open,
        disabled := people.isEmpty,
        onClick.stopPropagation --> (_ => AppState.openPeople.update(now => Option.unless(now.contains(key))(key))),
        s"${interested.fold("♡")(if _ then "♥" else "✗")} ${people.size}",
      )
    }

    val card = Card(
      cls := "TopicCard",
      cls := tw"relative mb-0!",
      cls("on") := interested.contains(true),
      interested.map(yes => dataAttr("vote") := (if yes then "yes" else "no")),
      transition.map(slide),
      mods,
      div(
        cls := tw"flex items-center gap-3",
        div(
          cls := tw"flex min-w-0 flex-1 flex-col gap-1",
          name.amend(cls := tw"font-semibold wrap-break-word"),
          Option.when(votes.nonEmpty || details.nonEmpty)(div(cls := tw"flex flex-wrap items-center gap-2", votes, details)),
        ),
        Option.when(actions.nonEmpty)(div(cls := tw"flex flex-col items-center gap-1", actions)),
      ),
      child.maybe <-- open.map(Option.when(_)(names(people))),
    )

    if left.isEmpty && right.isEmpty then card else SwipeCard(card, left, right)

  /** In from one card's height above, out to one below. */
  private def slide(t: Transition): Modifier[HtmlElement] =
    val y = t.signal.map {
      case TransitionStatus.Inserting => -100.0
      case TransitionStatus.Removing  => 100.0
      case TransitionStatus.Active    => 0.0
    }.spring
    Seq[Modifier[HtmlElement]](t.height, transform <-- y.map(pct => s"translateY($pct%)"))

  private def names(people: List[Person]): HtmlElement =
    ul(
      cls := "People",
      cls := tw"m-0 mt-2 flex list-none flex-col gap-2 p-0 text-sm",
      TapOutside(Val(true))(AppState.openPeople.set(None)),
      children <-- AppState.knownPeople.signal.map { known =>
        val shown = known.flatMap(k => k.displayName.map(k.username.toLowerCase -> _)).toMap
        people.map(_.unwrap).map(who =>
          li(
            cls := tw"flex items-center gap-2",
            img(cls := tw"size-7 rounded-full", src := Avatars.url(who, 40), alt := ""),
            shown.getOrElse(who.toLowerCase, who),
          )
        )
      },
    )
