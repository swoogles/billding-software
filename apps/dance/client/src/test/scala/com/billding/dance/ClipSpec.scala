package com.billding.dance

import zio.test.*

object ClipSpec extends ZIOSpecDefault:
  private def params(q: (String, String)*): String => Option[String] = q.toMap.get

  def spec = suite("A shared part of a video")(
    test("a loop round-trips through its link") {
      val q = Clip.query("abc", Clip(56, Some(64.5)))
      val back = Clip.parse(params(q.stripPrefix("?").takeWhile(_ != '#').split('&').toList.map(_.split('=') match
        case Array(k, v) => k -> v
        case other       => other(0) -> ""
      )*))
      assertTrue(q == "?video=abc&from=56&to=64.5#videos", back.contains("abc" -> Clip(56, Some(64.5))))
    },
    test("a moment has no end; a too-short or backwards loop is just its start; junk starts at zero") {
      assertTrue(
        Clip.parse(params("video" -> "abc", "from" -> "56")).contains("abc" -> Clip(56)),
        Clip.parse(params("video" -> "abc", "from" -> "56", "to" -> "56.2")).contains("abc" -> Clip(56)),
        Clip.parse(params("video" -> "abc", "from" -> "56", "to" -> "40")).contains("abc" -> Clip(56)),
        Clip.parse(params("video" -> "abc", "from" -> "soon")).contains("abc" -> Clip(0)),
        Clip.parse(params("from" -> "56")).isEmpty,
      )
    },
    test("times read like the player's, and the loop jumps back at its end") {
      assertTrue(
        Clip.time(56) == "0:56", Clip.time(64.5) == "1:04.5", Clip(56, Some(64)).label == "0:56–1:04",
        Clip(56).label == "from 0:56",
        Clip.loopBack(63.9, 56, 64).isEmpty, Clip.loopBack(64.02, 56, 64).contains(56.0),
      )
    },
  )
