package co.wtf.openspaces.components

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js.Thenable.Implicits.*

/** Linking a Slack account: a round Slack button in the bar until it's linked (the prompt), and
  * the state with Unlink in Settings.
  */
object SlackLinkButton:
  private def authHref(user: String) = s"/slack/auth?github_username=$user"

  /** In the bar: only while Slack isn't linked. */
  def apply(username: Signal[String], slackLinked: Signal[Boolean]): Modifier[HtmlElement] =
    child <-- slackLinked.map {
      case true => emptyNode
      case false =>
        a(
          cls := "bar-icon SlackLinkButton--unlinked",
          href <-- username.map(authHref),
          title := "Connect Slack to get @mentions",
          aria.label := "Connect Slack",
          img(src := "/images/slack.svg", cls := "SlackIcon", alt := "", widthAttr := 20, heightAttr := 20),
        )
    }

  /** In Settings: whether it's linked, and the way to link or unlink. */
  def settings(username: Signal[String], slackLinked: Signal[Boolean]): HtmlElement =
    div(
      cls := "SlackLinkButton",
      child <-- username.combineWith(slackLinked).map { (user, linked) =>
        if linked then
          div(
            cls := "SlackLinkButton--linked settings-toggle",
            span(cls := "settings-toggle-text", span("Linked"), span(cls := "hint", "@mentions reach you in Slack.")),
            button(
              typ := "button",
              cls := "button small SlackLinkButton-unlink",
              "Unlink",
              onClick --> { _ =>
                dom.fetch(s"/slack/unlink?github_username=$user", new dom.RequestInit { method = dom.HttpMethod.POST })
                  .toFuture
                  .onComplete(_ => dom.window.location.reload())
              },
            ),
          )
        else
          div(
            cls := "settings-toggle",
            span(cls := "settings-toggle-text", span("Not linked"), span(cls := "hint", "Link Slack to get @mentions.")),
            a(cls := "button small", href := authHref(user), "Connect Slack"),
          )
      },
    )
