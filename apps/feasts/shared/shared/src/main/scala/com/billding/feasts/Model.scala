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
