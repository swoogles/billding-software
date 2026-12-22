package co.wtf.openspaces.components.lightning_talks

import com.raquo.laminar.api.L.{*, given}
import com.billding.platform.client.{Actions, Button, Pill, Text}
import com.jamesward.tailwind4s.tw

import co.wtf.openspaces.*
import co.wtf.openspaces.lighting_talks.*
import co.wtf.openspaces.components.Ui

object LightningTalksView:

  def apply(
    lightningTalkState: Var[LightningTalkState],
    name: StrictSignal[Person],
    showAdminControls: Signal[Boolean],
    sendLightningAction: LightningTalkAction => Unit,
    setErrorMsg: Observer[Option[String]],
    connectionStatus: ConnectionStatusUI,
  ): HtmlElement =
    val $myProposal = Signal
      .combine(lightningTalkState.signal, name)
      .map { case (state, user) =>
        state.proposalForSpeaker(user)
      }

    div(
      // Nothing to show until you sign up for a talk.
      cls := tw"empty:hidden",
      child.maybe <-- $myProposal.map(_.map { proposal =>
        div(
          cls := Ui.Section,
          h3(cls := Ui.SectionTitle, "Your lightning talk"),
          div(cls := tw"my-2 flex items-center gap-2", Pill(LightningTalkProposalCard.locationLabel(proposal)), LightningTalkProposalCard.slack(proposal)),
          Text.hint("Spots will be randomly assigned...sometime. TBD."),
          Button.quiet(
            "Opt out of lightning talks",
            onClick --> { _ =>
              if !connectionStatus.checkReady() then setErrorMsg.onNext(Some("Reconnecting... please wait and try again."))
              else sendLightningAction(LightningTalkAction.SetParticipation(name.now(), participating = false))
            },
          ),
        )
      }),
      child.maybe <-- showAdminControls.map(Option.when(_)(
        Actions(Button("Draw For Next Night", onClick --> (_ => sendLightningAction(LightningTalkAction.DrawForNextNight(AppState.name.now())))))
      )),
    )
