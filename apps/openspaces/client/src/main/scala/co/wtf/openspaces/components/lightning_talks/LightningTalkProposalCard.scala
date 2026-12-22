package co.wtf.openspaces.components.lightning_talks

import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}

import co.wtf.openspaces.components.SlackThread
import co.wtf.openspaces.lighting_talks.*
import neotype.unwrap

/** Someone's lightning talk: where it stands, its Slack thread, and its line in the night's list. */
object LightningTalkProposalCard:
  def nightLabel(night: LightningTalkNight): String =
    night match
      case LightningTalkNight.Tuesday  => "Tuesday Night"
      case LightningTalkNight.Thursday => "Thursday Night"

  def locationLabel(proposal: LightningTalkProposal): String =
    proposal.assignment match
      case Some(assignment) => s"${nightLabel(assignment.night)} slot #${assignment.slot.unwrap}"
      case None             => "Waiting for a slot"

  def slack(proposal: LightningTalkProposal): Modifier[HtmlElement] =
    SlackThread(proposal.slackThreadUrl, _.lightningTalks.get(proposal.id.unwrap.toString))

  /** The night's numbered slots, taken or open. */
  def night(slots: Seq[(Int, Option[LightningTalkProposal])]): HtmlElement =
    ol(
      cls := tw"m-0 flex list-none flex-col divide-y divide-night-100 p-0",
      slots.map((slot, taken) =>
        li(
          cls := tw"flex items-center gap-3 py-2",
          span(cls := "muted", cls := tw"w-6 text-sm", s"$slot"),
          taken match
            case Some(proposal) => List[Modifier[HtmlElement]](span(cls := tw"flex-1 font-semibold", proposal.speakerName), slack(proposal))
            case None           => List(span(cls := "muted", "Open slot")),
        )
      ),
    )
