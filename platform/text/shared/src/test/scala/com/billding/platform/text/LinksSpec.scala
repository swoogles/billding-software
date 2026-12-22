package com.billding.platform.text

import zio.test.*
import Links.Piece.*

object LinksSpec extends ZIOSpecDefault:
  def spec = suite("Links in wish lists")(
    test("a link among other words becomes a link; the words stay") {
      assertTrue(Links.split("Size M please: https://example.com/shirt?c=blue thanks!") ==
        List(Text("Size M please: "), Link("https://example.com/shirt?c=blue", "https://example.com/shirt?c=blue"), Text(" thanks!")))
    },
    test("closing punctuation stays outside the link, but a link's own brackets stay in") {
      assertTrue(
        Links.split("A book (https://example.com/b).") == List(Text("A book ("), Link("https://example.com/b", "https://example.com/b"), Text(").")),
        Links.split("https://en.wikipedia.org/wiki/Tea_(drink)") == List(Link("https://en.wikipedia.org/wiki/Tea_(drink)", "https://en.wikipedia.org/wiki/Tea_(drink)")),
      )
    },
    test("several links, www. ones and lines without any") {
      assertTrue(
        Links.split("www.rei.com/x or http://a.co/y\nsocks") ==
          List(Link("www.rei.com/x", "https://www.rei.com/x"), Text(" or "), Link("http://a.co/y", "http://a.co/y"), Text("\nsocks")),
        Links.split("just socks") == List(Text("just socks")),
        Links.split("javascript:alert(1) ftp://x").forall { case Text(_) => true; case _ => false },
      )
    },
  )
