package com.billding.platform.text

/** Finds web links in free text (a wish list, something shared from another app), so the page can make them tappable while keeping
  * the words around them. `https://…`, `http://…` and bare `www.…` count; a sentence's closing
  * punctuation stays outside the link.
  */
object Links:
  enum Piece:
    case Text(text: String)
    case Link(label: String, href: String)

  private val Url        = """(?i)\b(?:https?://|www\.)[^\s<>"']+""".r
  private val Trailing   = ".,;:!?)]}'\""

  def split(text: String): List[Piece] =
    val out  = List.newBuilder[Piece]
    var last = 0
    Url.findAllMatchIn(text).foreach { m =>
      // "(see https://x.com/a)." keeps the ")." outside, unless the link opened a bracket itself.
      var url = m.matched
      while url.nonEmpty && Trailing.contains(url.last) && !(url.last == ')' && url.count(_ == '(') >= url.count(_ == ')')) do
        url = url.dropRight(1)
      val end = m.start + url.length
      if m.start > last then out += Piece.Text(text.substring(last, m.start))
      out += Piece.Link(url, if url.toLowerCase.startsWith("www.") then s"https://$url" else url)
      last = end
    }
    if last < text.length then out += Piece.Text(text.substring(last))
    out.result()

  /** The first whole web address (`http://…` or `https://…`) in some text, as shared from another app. */
  def first(text: String): Option[String] =
    split(text).collectFirst { case Piece.Link(label, href) if label == href => href }
