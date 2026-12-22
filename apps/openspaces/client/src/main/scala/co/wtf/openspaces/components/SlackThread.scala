package co.wtf.openspaces.components

import co.wtf.openspaces.{AppState, SlackReplyCounts}
import com.billding.platform.client.Pill
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.*

/** The link to something's Slack thread, with how many replies it has. */
object SlackThread:
  def apply(url: Option[String], replies: SlackReplyCounts => Option[Int]): Modifier[HtmlElement] =
    url.map(to =>
      a(
        href := to, target := "_blank", title := "Discuss in Slack",
        cls := tw"inline-flex items-center gap-1",
        img(src := "/images/slack.svg", alt := "Slack", cls := tw"size-4"),
        child.maybe <-- AppState.slackReplyCounts.signal.map(replies(_).filter(_ > 0).map(n => Pill(n.toString))),
      )
    )
