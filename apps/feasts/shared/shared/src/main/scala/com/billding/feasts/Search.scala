package com.billding.feasts

import com.billding.cookbook.{Ingredient, Ingredients, Text}

object Search:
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
    val words = Text.fold(query).split("\\s+").toList.filter(_.nonEmpty)
    if words.isEmpty then list
    else
      val matched = list.flatMap { r =>
        val title    = Text.fold(r.title)
        val searched = (title :: r.ingredients.map(i => Text.fold(i.name))).mkString("\n")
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
