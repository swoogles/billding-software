package com.billding.feasts

import com.billding.platform.text.*
import com.billding.cookbook.Ingredient
import zio.json.*

/** `uses`: the ingredient ids this step uses, for cook mode. */
final case class Step(id: String, text: String, uses: List[String] = Nil) derives JsonCodec

final case class Recipe(
  id: String,
  title: String,
  servings: Option[Int] = None,
  ingredients: List[Ingredient] = Nil,
  steps: List[Step] = Nil,
  notes: Option[String] = None,
  sourceUrl: Option[String] = None,
  tags: List[String] = Nil,
  createdBy: String = "",
  updatedBy: String = "",
  /** ISO-8601 instants. */
  createdAt: String = "",
  updatedAt: String = "",
) derives JsonCodec:
  /** What has to be bought comes first, keeping the recipe's order within each group. Steps
    * point at ingredients by id, so moving them breaks nothing.
    */
  def groceriesFirst: Recipe = copy(ingredients = ingredients.filter(_.onList) ++ ingredients.filterNot(_.onList))

/** A recipe's place on the List app's Groceries: how many rows carry its amounts (0: none), and
  * after a removal, its id for Undo.
  */
final case class GroceryStatus(items: Int, removal: Option[String] = None) derives JsonCodec

/** The ingredients (by id) to put on Groceries: the ones left on in the recipe page's toggles. */
final case class AddGroceries(ingredients: List[String]) derives JsonCodec

/** What the form sends: a recipe without its id and who/when, which the server sets. */
final case class RecipeDraft(
  title: String,
  servings: Option[Int] = None,
  ingredients: List[Ingredient] = Nil,
  steps: List[Step] = Nil,
  notes: Option[String] = None,
  sourceUrl: Option[String] = None,
  tags: List[String] = Nil,
) derives JsonCodec:
  /** Blank leftovers from the editor (rows with no name, empty text) don't get saved. */
  def tidy: RecipeDraft = copy(
    title = title.trim,
    servings = servings.filter(_ > 0),
    ingredients = ingredients.filter(_.name.trim.nonEmpty).map(i => i.copy(name = i.name.trim, prep = i.prep.flatMap(_.nonBlank))),
    notes = notes.flatMap(_.nonBlank),
    sourceUrl = sourceUrl.flatMap(_.nonBlank),
    tags = tags.map(_.trim.toLowerCase).filter(_.nonEmpty).distinct,
  )

  /** Tidied and ready to save, or why not. */
  def valid: Either[String, RecipeDraft] =
    Some(tidy).filter(_.title.nonEmpty).toRight("A recipe needs a title.")
