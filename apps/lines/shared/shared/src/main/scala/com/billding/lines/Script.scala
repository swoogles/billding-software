package com.billding.lines

import zio.json.*

/** A play, read from the plain script format every play here is kept in, and that people paste
  * in for their own:
  *
  * {{{
  * # Hamlet
  * ## ACT I
  * ### SCENE I. Elsinore. A platform before the castle.
  * (Enter BERNARDO and FRANCISCO)
  *
  * BERNARDO: Who's there?
  *
  * FRANCISCO: Nay, answer me: stand, and unfold yourself.
  * And I am sick at heart.
  *
  * CORNELIUS & VOLTIMAND: In that and all things will we show our duty.
  * }}}
  *
  * A speech starts with its speaker's name in capitals and a colon; the lines after it, up to a
  * blank line or the next speaker, are the rest of it. A line in (parentheses) or [brackets] is
  * a stage direction. `#` is the title, `##` and `###` are acts and scenes.
  */
final case class Script(title: String, blocks: Vector[Block]):
  /** Everyone who speaks, most lines first. */
  lazy val characters: List[String] =
    blocks.collect { case s: Block.Speech => s }
      .flatMap(s => s.speakers.map(_ -> s.lines.count(!Script.isDirection(_))))
      .groupMapReduce(_._1)(_._2)(_ + _)
      .toList.sortBy((name, lines) => (-lines, name)).map(_._1)

  /** Where each act or scene starts, as a block index and a label ("ACT I · SCENE II"). */
  lazy val sections: List[Section] =
    val scenes = blocks.exists { case Block.Heading(3, _) => true; case _ => false }
    var act = ""
    blocks.zipWithIndex.toList.flatMap {
      case (Block.Heading(2, text), i) =>
        act = text
        Option.when(!scenes)(Section(i, text))
      case (Block.Heading(3, text), i) =>
        Some(Section(i, if act.isEmpty then text else s"$act · ${Script.shortScene(text)}"))
      case _ => None
    }

  /** The blocks from section `from` up to (not including) the section after `to`, both by
    * position in [[sections]]. Out of range means the whole script.
    */
  def range(from: Option[Int], to: Option[Int]): Range =
    val start = from.flatMap(sections.lift).fold(0)(_.block)
    val end   = to.flatMap(t => sections.lift(t + 1)).fold(blocks.size)(_.block)
    start until math.max(start, end)

  /** The blocks in `range` where `character` speaks, in order: what « ‹ › » step through. */
  def linesOf(character: String, range: Range): Vector[Int] =
    range.filter(i => blocks(i) match { case Block.Speech(who, _) => who.contains(character); case _ => false }).toVector

  /** The speech just before block `i` that isn't `character`'s: their cue. */
  def cueBefore(i: Int, character: String): Option[(Int, Block.Speech)] =
    (i - 1 to 0 by -1).iterator.map(j => (j, blocks(j))).collectFirst {
      case (j, s: Block.Speech) if !s.speakers.contains(character) => (j, s)
    }

final case class Section(block: Int, label: String)

enum Block:
  case Heading(level: Int, text: String)
  case Direction(text: String)
  /** `lines` may include stage directions, in parentheses or brackets. */
  case Speech(speakers: List[String], lines: Vector[String])

object Script:
  private val SpeechStart = """^([A-Z][A-Z0-9.'\- ]*[A-Z0-9.](?:\s*&\s*[A-Z][A-Z0-9.'\- ]*[A-Z0-9.])*)\s*:\s*(.*)$""".r

  def isDirection(line: String): Boolean =
    val t = line.trim
    (t.startsWith("(") && t.endsWith(")")) || (t.startsWith("[") && t.endsWith("]"))

  /** "SCENE II. A room in the castle." to "SCENE II". */
  def shortScene(text: String): String = text.takeWhile(_ != '.').trim

  def parse(text: String): Script =
    var title  = ""
    val blocks = Vector.newBuilder[Block]
    var speech = Option.empty[Block.Speech]
    def close(): Unit = { speech.foreach(blocks += _); speech = None }

    text.linesIterator.map(_.trim).foreach {
      case ""                                      => close()
      case t if t.startsWith("###")                => close(); blocks += Block.Heading(3, t.drop(3).trim)
      case t if t.startsWith("##")                 => close(); blocks += Block.Heading(2, t.drop(2).trim)
      case t if t.startsWith("#")                  => close(); if title.isEmpty then title = t.drop(1).trim else blocks += Block.Heading(2, t.drop(1).trim)
      case SpeechStart(who, first) if who.count(_.isLetter) >= 2 =>
        close()
        val speakers = who.split("&").map(_.trim).filter(_.nonEmpty).toList
        speech = Some(Block.Speech(speakers, Vector(first).filter(_.nonEmpty)))
      case t =>
        speech match
          case Some(s) => speech = Some(s.copy(lines = s.lines :+ t))
          case None    => blocks += Block.Direction(t)
    }
    close()
    Script(if title.isEmpty then "Untitled" else title, blocks.result())

/** How a character's own lines are shown while practicing. */
enum View(val id: String, val label: String):
  case Full         extends View("full", "Whole script")
  case Cues         extends View("cues", "My lines blank")
  case FirstWords   extends View("first-words", "First word of each sentence")
  case FirstLetters extends View("first-letters", "First letter of each word")

object View:
  def fromId(id: String): View = View.values.find(_.id == id).getOrElse(Full)

/** One word of a line being practiced: shown whole, or as a hint (a first letter, or nothing)
  * until it's tapped.
  */
final case class Word(text: String, hint: Option[String])

object Practice:
  private val Sentence = """[.!?;:]['")\]]*$""".r

  /** `line` as words, each shown or hinted, for `view`. Stage directions are always shown. */
  def words(line: String, view: View): List[Word] =
    val words = line.split("\\s+").toList.filter(_.nonEmpty)
    if Script.isDirection(line) || view == View.Full then words.map(Word(_, None))
    else
      view match
        case View.Cues => words.map(w => Word(w, Some("")))
        case View.FirstWords =>
          // The first word of each sentence stays; the rest hide.
          words.foldLeft((List.empty[Word], true)) { case ((acc, startsSentence), w) =>
            val word = if startsSentence then Word(w, None) else Word(w, Some(""))
            (word :: acc, Sentence.findFirstIn(w).isDefined)
          }._1.reverse
        case _ => words.map(w => Word(w, Some(firstLetter(w))))

  /** "Who's" to "W", "'tis," to "'t,", keeping the punctuation that helps the rhythm. */
  def firstLetter(word: String): String =
    val lead  = word.takeWhile(c => !c.isLetterOrDigit)
    val rest  = word.drop(lead.length)
    val trail = rest.reverse.takeWhile(c => !c.isLetterOrDigit).reverse
    if rest.isEmpty then word else lead + rest.take(1) + trail

/** A public-domain play this app carries. */
final case class Play(id: String, title: String) derives JsonCodec

object Plays:
  val all: List[Play] = List(
    Play("hamlet", "Hamlet"),
    Play("macbeth", "Macbeth"),
    Play("romeo-and-juliet", "Romeo and Juliet"),
    Play("midsummer", "A Midsummer Night's Dream"),
    Play("much-ado", "Much Ado About Nothing"),
    Play("othello", "Othello"),
    Play("king-lear", "King Lear"),
    Play("julius-caesar", "Julius Caesar"),
    Play("taming-of-the-shrew", "The Taming of the Shrew"),
    Play("comedy-of-errors", "The Comedy of Errors"),
    Play("alls-well", "All's Well That Ends Well"),
  )

  def path(id: String): String = s"/plays/$id.txt"

/** Someone's own script, kept private to them. */
final case class MyScript(id: String, title: String, text: String, updatedAt: String) derives JsonCodec
final case class MyScriptInfo(id: String, title: String, updatedAt: String) derives JsonCodec
final case class SaveScript(text: String) derives JsonCodec:
  /** The script as it will be kept, or why it can't be. */
  def parse: Either[String, SaveScript.Checked] =
    lazy val script = Script.parse(text)
    if text.length > SaveScript.MaxLength then Left("That script is too long (600 KB at most).")
    else if script.characters.isEmpty then
      Left("No speeches found. Start each speech with the speaker's name in capitals and a colon, like HAMLET: To be, or not to be.")
    else Right(SaveScript.Checked(script.title.take(200), text, script.characters.size))

object SaveScript:
  /** Big enough for any play (Hamlet is about 180 KB). */
  val MaxLength = 600_000

  final case class Checked(title: String, text: String, characters: Int)
final case class Saved(id: String, title: String, characters: Int) derives JsonCodec
