package com.billding.feasts

/** Units, amounts and ingredient lines, the way a cookbook writes them. Ported from the original
  * Family Feasts app (TypeScript), so recipes read the same.
  */
object Units:
  val all: List[String] = List(
    "tsp", "tbsp", "cup", "fl oz", "oz", "lb", "g", "kg", "ml", "l",
    "clove", "can", "package", "bunch", "sprig", "pinch", "slice", "stick", "head", "stalk",
  )
  private val known = all.toSet

  def isUnit(value: String): Boolean = known.contains(value)

  // Abbreviations stay as written; words take a plural.
  private val plurals = Map(
    "lb" -> "lbs", "cup" -> "cups", "clove" -> "cloves", "can" -> "cans", "package" -> "packages",
    "bunch" -> "bunches", "sprig" -> "sprigs", "pinch" -> "pinches", "slice" -> "slices",
    "stick" -> "sticks", "head" -> "heads", "stalk" -> "stalks",
  )

  def format(unit: String, amount: Option[Double]): String =
    if amount.exists(_ > 1) then plurals.getOrElse(unit, unit) else unit

  /** Words people type that mean a unit we know. */
  private val aliases = Map(
    "teaspoon" -> "tsp", "teaspoons" -> "tsp", "tsps" -> "tsp",
    "tablespoon" -> "tbsp", "tablespoons" -> "tbsp", "tbsps" -> "tbsp", "tbs" -> "tbsp",
    "cups" -> "cup", "c" -> "cup",
    "ounce" -> "oz", "ounces" -> "oz", "ozs" -> "oz",
    "fluid ounce" -> "fl oz", "fluid ounces" -> "fl oz", "floz" -> "fl oz",
    "pound" -> "lb", "pounds" -> "lb", "lbs" -> "lb",
    "gram" -> "g", "grams" -> "g", "kilogram" -> "kg", "kilograms" -> "kg",
    "milliliter" -> "ml", "milliliters" -> "ml", "millilitre" -> "ml",
    "liter" -> "l", "liters" -> "l", "litre" -> "l", "litres" -> "l",
    "cloves" -> "clove", "cans" -> "can", "packages" -> "package", "pkg" -> "package",
    "bunches" -> "bunch", "sprigs" -> "sprig", "pinches" -> "pinch", "slices" -> "slice",
    "sticks" -> "stick", "heads" -> "head", "stalks" -> "stalk",
  )

  def matchUnit(word: String): Option[String] =
    val key = word.toLowerCase.stripSuffix(".")
    if isUnit(key) then Some(key) else aliases.get(key)

object Amounts:
  private val glyphs = List(
    1.0 / 2 -> "½", 1.0 / 3 -> "⅓", 2.0 / 3 -> "⅔", 1.0 / 4 -> "¼", 3.0 / 4 -> "¾",
    1.0 / 5 -> "⅕", 2.0 / 5 -> "⅖", 3.0 / 5 -> "⅗", 4.0 / 5 -> "⅘",
    1.0 / 6 -> "⅙", 5.0 / 6 -> "⅚", 1.0 / 8 -> "⅛", 3.0 / 8 -> "⅜", 5.0 / 8 -> "⅝", 7.0 / 8 -> "⅞",
  )
  private val glyphValues = glyphs.map((v, g) => g -> v).toMap
  private val Tolerance   = 0.01
  private val MixedFraction = """^(\d+)\s+(\d+)\s*/\s*(\d+)$""".r
  private val BareFraction  = """^(\d+)\s*/\s*(\d+)$""".r
  private val Decimal       = """^\d*\.?\d+$""".r

  /** "1 1/2", "1.5", "1½", "½" and "3" all mean something here. */
  def parse(input: String): Option[Double] =
    val text = input.trim
    if text.isEmpty then None
    else
      val glyphTotal = glyphValues.collect { case (g, v) if text.contains(g) => v }
      val rest       = text.map(c => if glyphValues.contains(c.toString) then ' ' else c).trim
      val restValue: Option[Option[Double]] =
        if rest.isEmpty then Some(None)
        else rest match
          case MixedFraction(w, n, d) => Some(Some(w.toDouble + n.toDouble / d.toDouble))
          case BareFraction(n, d)     => Some(Some(n.toDouble / d.toDouble))
          case Decimal()              => Some(Some(rest.toDouble))
          case _                      => None
      restValue.flatMap { r =>
        val parts = glyphTotal.toList ++ r.toList
        val total = parts.sum
        Option.when(parts.nonEmpty && total > 0 && !total.isInfinite && !total.isNaN)(math.round(total * 1000) / 1000.0)
      }

  /** 1.5 reads as 1½; 0.333 as ⅓; 3 as 3. */
  def format(amount: Option[Double]): String = amount.fold("") { a =>
    val whole    = math.floor(a).toLong
    val fraction = a - whole
    if fraction < Tolerance then whole.toString
    else
      glyphs.collectFirst { case (v, g) if math.abs(fraction - v) < Tolerance => if whole > 0 then s"$whole$g" else g }
        .getOrElse {
          val rounded = math.round(a * 100) / 100.0
          if rounded == math.floor(rounded) then rounded.toLong.toString else rounded.toString
        }
  }

object Ingredients:
  /** "1 yellow onion, finely diced": what the recipe page shows. */
  def format(i: Ingredient): String =
    val head = List(Amounts.format(i.amount)) ++ i.unit.map(Units.format(_, i.amount)) :+ i.name
    val line = head.filter(_.nonEmpty).mkString(" ")
    i.prep.filter(_.nonEmpty).fold(line)(p => s"$line, $p")

  /** "ground beef 2 lbs": name first, because in a store you look for the thing before the
    * amount. Commas are stripped: Listonic splits its item list on them.
    */
  def forListonic(i: Ingredient): String =
    val name = i.name.replaceAll("[,<>]", " ").replaceAll("\\s+", " ").trim
    if name.isEmpty then ""
    else if i.amount.isEmpty then name
    else (name + " " + (List(Amounts.format(i.amount)) ++ i.unit.map(Units.format(_, i.amount))).mkString(" ")).trim

  def toListonicItems(ingredients: List[Ingredient]): String =
    ingredients.filter(_.onList).map(forListonic).filter(_.nonEmpty).mkString(", ")

  private val Pantry     = """(?i).*\b(salt|pepper|water|oil|olive oil)\b.*""".r
  private val AmountWord = """^[\d/½⅓⅔¼¾⅕⅖⅗⅘⅙⅚⅛⅜⅝⅞.]+$""".r

  /** Best effort at pulling "1 1/2 cups flour, sifted" apart: for pasted blocks, and for recipes
    * written before ingredients had fields.
    */
  def parseLine(line: String, id: String): Ingredient =
    val beforeComma :: rest = line.split(",", -1).toList: @unchecked
    val prep  = rest.mkString(",").trim
    var words = beforeComma.trim.split("\\s+").toList.filter(_.nonEmpty)
    val amountWords = words.takeWhile(w => AmountWord.matches(w))
    words = words.drop(amountWords.size)
    val amount = Option.when(amountWords.nonEmpty)(Amounts.parse(amountWords.mkString(" "))).flatten
    val unit =
      if words.size > 1 then Units.matchUnit(words.head).map { u => words = words.tail; u }
      else None
    Ingredient(
      id = id,
      name = words.mkString(" ").trim,
      amount = amount,
      unit = unit,
      prep = Option.when(prep.nonEmpty)(prep),
      onList = !Pantry.matches(line.replace('\n', ' ')),
    )

object Search:
  /** Lowercase, with accents dropped, so "jalapeno" finds "Jalapeño". */
  def fold(value: String): String =
    // Combining accents, by range: Scala.js can't use \p{M} without targeting ES2018.
    Platform.nfd(value).replaceAll("[\u0300-\u036f]", "").toLowerCase

  /** True when some word in the text starts with what was typed. */
  private def startsAWord(text: String, typed: String): Boolean =
    var at    = text.indexOf(typed)
    var found = false
    while at != -1 && !found do
      if at == 0 || !Character.isLetterOrDigit(text.charAt(at - 1)) then found = true
      else at = text.indexOf(typed, at + 1)
    found

  /** Titles and ingredient names only, so a common word like "cook" doesn't match every recipe.
    * Each typed word has to begin a word there ("oil" finds "olive oil", not "boil"). Recipes with
    * every word in the title come first; otherwise the list keeps its order.
    */
  def recipes(list: List[Recipe], query: String): List[Recipe] =
    val words = fold(query).split("\\s+").toList.filter(_.nonEmpty)
    if words.isEmpty then list
    else
      val matched = list.flatMap { r =>
        val title    = fold(r.title)
        val searched = (title :: r.ingredients.map(i => fold(i.name))).mkString("\n")
        Option.when(words.forall(startsAWord(searched, _)))((r, words.forall(startsAWord(title, _))))
      }
      matched.filter(_._2).map(_._1) ++ matched.filterNot(_._2).map(_._1)

/** Turning the form's text boxes into recipe parts and back. */
object Forms:
  def ingredientLines(block: String, newId: () => String): List[Ingredient] =
    block.split("\n").toList.map(_.trim).filter(_.nonEmpty).map(Ingredients.parseLine(_, newId()))

  /** Steps are separated by a blank line (or by "2." numbering). Each step keeps its id and its
    * ticked ingredients when its text is edited in place, so fixing a typo doesn't undo ticks.
    */
  def steps(block: String, existing: List[Step], newId: () => String): List[Step] =
    val texts = block.split("""\n\s*\n|\n(?=\s*\d+[.)]\s)""").toList
      .map(_.replaceFirst("""^\s*\d+[.)]\s*""", "").trim)
      .filter(_.nonEmpty)
    texts.zipWithIndex.map((text, i) => existing.lift(i).fold(Step(newId(), text))(prev => prev.copy(text = text)))

  def stepsText(steps: List[Step]): String = steps.map(_.text).mkString("\n\n")

  def tags(value: String): List[String] = value.split(",").toList.map(_.trim.toLowerCase).filter(_.nonEmpty)
