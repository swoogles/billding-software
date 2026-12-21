package com.billding.feasts

import zio.json.*

/** One line of a recipe. `name` is the thing itself ("yellow onion"), what the grocery list gets;
  * `prep` is how it's cut or treated, never sent to the list.
  */
final case class Ingredient(
  id: String,
  name: String,
  amount: Option[Double] = None,
  unit: Option[String] = None,
  prep: Option[String] = None,
  onList: Boolean = true,
) derives JsonCodec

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
    ingredients = ingredients.filter(_.name.trim.nonEmpty).map(i => i.copy(name = i.name.trim, prep = i.prep.map(_.trim).filter(_.nonEmpty))),
    notes = notes.map(_.trim).filter(_.nonEmpty),
    sourceUrl = sourceUrl.map(_.trim).filter(_.nonEmpty),
    tags = tags.map(_.trim.toLowerCase).filter(_.nonEmpty).distinct,
  )
