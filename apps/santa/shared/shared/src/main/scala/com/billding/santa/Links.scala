package com.billding.santa

/** Finds web links in free text (a wish list), so the page can make them tappable while keeping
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
