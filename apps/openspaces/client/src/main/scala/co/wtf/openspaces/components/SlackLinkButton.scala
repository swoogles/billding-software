package co.wtf.openspaces.components

import com.raquo.laminar.api.L.{*, given}
import com.jamesward.tailwind4s.tw

/** Button component for linking/unlinking Slack account.
  * Shows "Connect Slack" when not linked, "Slack Connected" with unlink option when linked.
  */
object SlackLinkButton:
  def apply(
    username: Signal[String],
    slackLinked: Signal[Boolean],
  ): HtmlElement =
    div(
      cls := "SlackLinkButton",
      child <-- Signal.combine(username, slackLinked).map { case (user, linked) =>
        if linked then
          div(
            cls := "SlackLinkButton--linked",
            cls := tw"flex items-center gap-1.5 rounded-full bg-night-50 py-1 pr-1 pl-2.5 text-xs text-night-700",
            img(src := "/icons/slack.svg", cls := "SlackIcon", cls := tw"size-4"),
            span("Slack"),
            button(
              cls := "SlackLinkButton-unlink",
              cls := tw"rounded-full bg-white px-2 py-0.5 text-[11px] text-night-500 shadow-sm",
              "Unlink",
              onClick --> { _ =>
                // POST to /slack/unlink endpoint
                org.scalajs.dom.fetch(
                  s"/slack/unlink?github_username=$user",
                  new org.scalajs.dom.RequestInit {
                    method = org.scalajs.dom.HttpMethod.POST
                  }
                )
                // Refresh the page to update status
                org.scalajs.dom.window.location.reload()
              }
            )
          )
        else
          a(
            href <-- username.map(u => s"/slack/auth?github_username=$u"),
            cls := "SlackLinkButton--unlinked",
            cls := tw"flex items-center gap-1.5 rounded-full border border-night-100 bg-white py-1.5 pr-3 pl-2 text-xs font-semibold text-night-700 no-underline shadow-sm active:scale-95",
            title := "Connect Slack to get @mentions",
            img(src := "/icons/slack.svg", cls := "SlackIcon", cls := tw"size-4"),
            span("Connect Slack"),
          )
      }
    )
