package com.billding.platform.text

import zio.test.*

object TextSpec extends ZIOSpecDefault:
  def spec = suite("Text")(
    test("typed text is tidied") {
      assertTrue(
        "  milk ".nonBlank.contains("milk"), " \n".nonBlank.isEmpty, Option(" a ").nonBlank.contains("a"), Option(" ").nonBlank.isEmpty,
        " whole \n\t milk ".squished == "whole milk", " a  b\nc ".words == List("a", "b", "c"), "  ".words.isEmpty,
        "Jalapeño".folded == "jalapeno",
      )
    },
    test("a search ignores case and accents; a blank one finds everything") {
      assertTrue(
        Search.phrase(" CREME b")("Crème brûlée"), !Search.phrase("brulee creme")("Crème brûlée"), Search.phrase(" ")("x"),
        Search.allWords("brulee creme")("Crème", "brûlée"), !Search.allWords("creme pie")("Crème brûlée"), Search.allWords("")("x"),
      )
    },
    test("email addresses by shape") {
      assertTrue(EmailAddress.looksValid(" ana@example.com "), !EmailAddress.looksValid("ana@example"), !EmailAddress.looksValid("a b@example.com"),
        !EmailAddress.looksValid("a@x.com,b@x.com"),
        EmailAddress.firstName("jane.doe@example.com") == "Jane", EmailAddress.firstName("ana+x@example.com") == "Ana", EmailAddress.firstName("@example.com") == "@example.com")
    },
    test("HTML is escaped, in text and attributes") {
      assertTrue(Html.escape("""<a href="x">Tom & 'Jo'</a>""") == "&lt;a href=&quot;x&quot;&gt;Tom &amp; &#39;Jo&#39;&lt;/a&gt;")
    },
    test("phrases") {
      assertTrue(
        Phrase.count(1, "item") == "1 item", Phrase.count(0, "item") == "0 items", Phrase.count(2, "person", "people") == "2 people",
        Phrase.and(Nil) == "", Phrase.and(List("milk")) == "milk", Phrase.and(List("milk", "eggs")) == "milk and eggs",
        Phrase.and(Vector("milk", "eggs", "bread")) == "milk, eggs and bread",
        Phrase.dotted("2 lb", "", "Produce") == "2 lb · Produce",
        Phrase.problems(List("choose a piece", "too long")) == "Choose a piece; too long",
        Phrase.problems(List("a", "b", "c", "d"), "That can't be saved") == "That can't be saved: a; b; c.",
      )
    },
    test("minutes and seconds") {
      assertTrue(
        MinSec.format(86.9) == "1:26", MinSec.format(-3) == "0:00", MinSec.tenths(5.25) == "0:05.2", MinSec.tenths(12.7) == "0:12.7",
        MinSec.tenths(59.99) == "0:59.9", MinSec.short(56) == "0:56", MinSec.short(64.5) == "1:04.5", MinSec.short(59.97) == "1:00",
      )
    },
    test("the first whole link in shared text") {
      assertTrue(Links.first("Try this! https://example.com/chili?x=1).").contains("https://example.com/chili?x=1"),
        Links.first("see www.example.com").isEmpty, Links.first("no link").isEmpty)
    },
  )
