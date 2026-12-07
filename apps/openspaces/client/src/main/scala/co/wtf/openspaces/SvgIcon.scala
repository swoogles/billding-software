package co.wtf.openspaces

import com.raquo.laminar.api.L.*
import neotype.unwrap
import co.wtf.openspaces.discussions.VotingState

/** Where a person's picture comes from: GitHub for a GitHub login, else (someone who signed in
  * with Google, named by their email) a circle with their initial.
  */
object Avatars {
  def url(name: String, size: Int): String =
    if !name.contains("@") then s"https://github.com/$name.png?size=$size"
    else
      val initial = name.headOption.map(_.toUpper).filter(_.isLetterOrDigit).getOrElse('?')
      val svg =
        s"""<svg xmlns="http://www.w3.org/2000/svg" width="$size" height="$size" viewBox="0 0 40 40">""" +
          """<circle cx="20" cy="20" r="20" fill="#7b8794"/>""" +
          s"""<text x="20" y="26" text-anchor="middle" font-family="sans-serif" font-size="18" fill="#fff">$initial</text></svg>"""
      "data:image/svg+xml;charset=utf-8," + scala.scalajs.js.URIUtils.encodeURIComponent(svg)
}

object GitHubAvatar {

  def apply(
    facilitator: Person,
    clsName: String = "",
  ): HtmlElement =
    img(
      cls := "github-avatar",
      if clsName.nonEmpty then cls := clsName else emptyMod,
      src := Avatars.url(facilitator.unwrap, 100),
      alt := s"${facilitator.unwrap}'s GitHub avatar",
      title := facilitator.unwrap,
    )

  /** Creates a GitHub avatar with voting state styling and accessibility attributes.
    *
    * Wraps the img in a span so CSS pseudo-elements (like X overlay) can be applied.
    *
    * @param facilitator
    *   The GitHub username of the topic facilitator
    * @param votingState
    *   The user's voting state for the associated topic
    * @param topicName
    *   The topic name for screen reader context
    * @param additionalClasses
    *   Any additional CSS classes to apply
    */
  def withVotingState(
    facilitator: Person,
    votingState: VotingState,
    topicName: String,
    additionalClasses: String = "",
  ): HtmlElement =
    // Wrap in span so ::before/::after pseudo-elements work for X overlay
    span(
      cls := "avatar-wrapper",
      cls := votingState.cssClass,
      if additionalClasses.nonEmpty then cls := additionalClasses else emptyMod,
      img(
        cls := "github-avatar",
        src := Avatars.url(facilitator.unwrap, 100),
        alt := s"${facilitator.unwrap}'s GitHub avatar for $topicName",
        aria.label := s"$topicName - ${votingState.ariaLabel}",
        role := "img",
        title := s"${facilitator.unwrap} - ${votingState.ariaLabel}",
      ),
    )

}

object SvgIcon {

  def apply(
    glyphicon: Glyphicon,
    clsName: String = "",
  ) =
    img(
      cls := "glyphicon",
      if clsName.nonEmpty then cls := clsName else emptyMod,
      src := s"/glyphicons/${glyphicon.name}",
    )

  /** Creates an icon with voting state styling and accessibility attributes.
    *
    * @param glyphicon
    *   The icon to display
    * @param votingState
    *   The user's voting state for the associated topic
    * @param topicName
    *   The topic name for screen reader context
    * @param additionalClasses
    *   Any additional CSS classes to apply
    */
  def withVotingState(
    glyphicon: Glyphicon,
    votingState: VotingState,
    topicName: String,
    additionalClasses: String = "",
  ): HtmlElement =
    img(
      cls := "glyphicon",
      cls := votingState.cssClass,
      if additionalClasses.nonEmpty then cls := additionalClasses else emptyMod,
      src := s"/glyphicons/${glyphicon.name}",
      // Accessible label combining topic name and voting state
      aria.label := s"$topicName - ${votingState.ariaLabel}",
      // Role for screen readers to treat as meaningful image
      role := "img",
      // Title for tooltip on hover (helpful for sighted users too)
      title := votingState.ariaLabel,
    )

}
