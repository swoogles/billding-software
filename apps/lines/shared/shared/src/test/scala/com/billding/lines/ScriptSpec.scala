package com.billding.lines

import zio.test.*

object ScriptSpec extends ZIOSpecDefault:
  private val sample =
    """# Hamlet
      |## ACT I
      |### SCENE I. Elsinore. A platform before the castle.
      |(Enter BERNARDO and FRANCISCO)
      |
      |BERNARDO: Who's there?
      |
      |FRANCISCO: For this relief much thanks: 'tis bitter cold,
      |And I am sick at heart.
      |(Exit)
      |
      |### SCENE II. A room of state in the castle.
      |CORNELIUS & VOLTIMAND: In that and all things will we show our duty.
      |BERNARDO: Have you had quiet guard?
      |FRANCISCO: Not a mouse stirring.
      |## ACT II
      |### SCENE I. A room in Polonius' house.
      |BERNARDO: Well, good night.
      |""".stripMargin

  private val script = Script.parse(sample)

  def spec = suite("Script")(
    test("reads the title, headings, directions and speeches, with continuation lines") {
      assertTrue(
        script.title == "Hamlet",
        script.blocks(0) == Block.Heading(2, "ACT I"),
        script.blocks(2) == Block.Direction("(Enter BERNARDO and FRANCISCO)"),
        script.blocks(4) == Block.Speech(List("FRANCISCO"), Vector("For this relief much thanks: 'tis bitter cold,", "And I am sick at heart.", "(Exit)")),
      )
    },
    test("a speech starts at each speaker even without a blank line; shared lines name both") {
      assertTrue(
        script.blocks(6) == Block.Speech(List("CORNELIUS", "VOLTIMAND"), Vector("In that and all things will we show our duty.")),
        script.blocks(7) == Block.Speech(List("BERNARDO"), Vector("Have you had quiet guard?")),
      )
    },
    test("a colon inside a verse line doesn't start a speech") {
      assertTrue(!script.characters.exists(_.startsWith("FOR THIS")), script.characters.head == "BERNARDO")
    },
    test("characters, most lines first, counting shared lines for each speaker but not directions") {
      assertTrue(script.characters == List("BERNARDO", "FRANCISCO", "CORNELIUS", "VOLTIMAND"))
    },
    test("sections are scenes labeled with their act, and a range runs from one to the end of another") {
      assertTrue(
        script.sections.map(_.label) == List("ACT I · SCENE I", "ACT I · SCENE II", "ACT II · SCENE I"),
        script.range(Some(1), Some(1)).map(script.blocks).toList.collect { case s: Block.Speech => s.speakers.head } ==
          List("CORNELIUS", "BERNARDO", "FRANCISCO"),
        script.range(None, None) == (0 until script.blocks.size),
      )
    },
    test("a character's lines, in a range, and the cue before each") {
      assertTrue(
        script.linesOf("BERNARDO", script.range(None, None)) == Vector(3, 7, 11),
        script.linesOf("BERNARDO", script.range(Some(1), Some(1))) == Vector(7),
        script.cueBefore(7, "BERNARDO").map(_._1).contains(6),
        script.cueBefore(3, "BERNARDO").isEmpty,
      )
    },
    test("a script without the format's headings still works") {
      val bare = Script.parse("TAMMY: I'm bored. Your house is so boring.\n\nCHARLIE: We could play Monopoly?")
      assertTrue(bare.title == "Untitled", bare.characters.toSet == Set("TAMMY", "CHARLIE"), bare.sections.isEmpty)
    },
  )

object PracticeSpec extends ZIOSpecDefault:
  private def shown(line: String, view: View) = Practice.words(line, view).map(w => w.hint.getOrElse(w.text)).mkString(" ")

  def spec = suite("Practice")(
    test("first letters keep the punctuation that carries the rhythm") {
      assertTrue(shown("'Tis now struck twelve; get thee to bed, Francisco.", View.FirstLetters) == "'T n s t; g t t b, F.")
    },
    test("first words show each sentence's first word and hide the rest") {
      val words = Practice.words("Not a mouse stirring. Well, good night!", View.FirstWords)
      assertTrue(words.filter(_.hint.isEmpty).map(_.text) == List("Not", "Well,"))
    },
    test("blank lines hide every word; the whole script hides none; directions always show") {
      assertTrue(
        Practice.words("Who's there?", View.Cues).forall(_.hint.contains("")),
        Practice.words("Who's there?", View.Full).forall(_.hint.isEmpty),
        Practice.words("(Exit Ghost)", View.FirstLetters).forall(_.hint.isEmpty),
      )
    },
  )
