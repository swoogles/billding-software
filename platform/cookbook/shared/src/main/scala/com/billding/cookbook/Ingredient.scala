package com.billding.cookbook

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
