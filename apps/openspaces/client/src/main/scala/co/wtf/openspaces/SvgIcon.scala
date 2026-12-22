package co.wtf.openspaces

import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.*
import neotype.unwrap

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
  /** @param label what it says for someone who can't see it, and on hover */
  def apply(person: Person, label: String = ""): HtmlElement =
    val says = if label.isEmpty then person.unwrap else label
    img(cls := tw"size-8 rounded-full object-cover", src := Avatars.url(person.unwrap, 100), alt := says, title := says)
}

object SvgIcon {
  def apply(glyphicon: Glyphicon): HtmlElement =
    img(cls := tw"size-8", src := s"/glyphicons/${glyphicon.name}", alt := "")
}
