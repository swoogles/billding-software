package com.billding.feasts

import zio.test.*

object CookbookSpec extends ZIOSpecDefault:
  def spec = suite("Cookbook")(
    test("amounts read and print the way a cookbook writes them") {
      assertTrue(
        Amounts.parse("1 1/2").contains(1.5), Amounts.parse("1½").contains(1.5), Amounts.parse("½").contains(0.5),
        Amounts.parse("3").contains(3.0), Amounts.parse("1.25").contains(1.25), Amounts.parse("a few").isEmpty,
        Amounts.format(Some(1.5)) == "1½", Amounts.format(Some(0.333)) == "⅓", Amounts.format(Some(3)) == "3",
        Amounts.format(Some(1.43)) == "1.43", Amounts.format(None) == "",
      )
    },
    test("an ingredient line comes apart into amount, unit, name and prep") {
      val i = Ingredients.parseLine("1 1/2 cups flour, sifted", "x")
      val salt = Ingredients.parseLine("salt to taste", "y")
      assertTrue(
        i.amount.contains(1.5), i.unit.contains("cup"), i.name == "flour", i.prep.contains("sifted"), i.onList,
        !salt.onList, Ingredients.format(i) == "1½ cups flour, sifted",
      )
    },
    test("the grocery list gets name first, without commas, and only what's on the list") {
      val items = List(
        Ingredient("a", "ground beef", Some(2), Some("lb")),
        Ingredient("b", "salt", onList = false),
        Ingredient("c", "onion, yellow", Some(1)),
      )
      assertTrue(items.filter(_.onList).map(Ingredients.forGroceries) == List("ground beef 2 lbs", "onion yellow 1"))
    },
    test("search matches the start of words in titles and ingredients, titles first") {
      val list = List(
        Recipe("1", "Boiled eggs", ingredients = List(Ingredient("i", "egg"))),
        Recipe("2", "Salad", ingredients = List(Ingredient("i", "olive oil"))),
        Recipe("3", "Oil-free jalapeño poppers"),
      )
      assertTrue(
        Search.recipes(list, "oil").map(_.id) == List("3", "2"),
        Search.recipes(list, "jalapeno").map(_.id) == List("3"),
        Search.recipes(list, "").size == 3,
      )
    },
  )

object FormsSpec extends ZIOSpecDefault:
  private def ids = { var n = 0; () => { n += 1; s"new$n" } }
  def spec = suite("Forms")(
    test("steps split on blank lines or numbering, and keep their ids and ticks when edited") {
      val before = List(Step("a", "Chop", List("onion")), Step("b", "Fry"))
      val after  = Forms.steps("Chop finely\n\nFry\n\nServe", before, ids)
      val numbered = Forms.steps("1. Chop\n2. Fry", Nil, ids)
      assertTrue(
        after.map(_.id) == List("a", "b", "new1"), after.head.uses == List("onion"), after.head.text == "Chop finely",
        numbered.map(_.text) == List("Chop", "Fry"),
      )
    },
    test("tags are lowercase and comma separated; a draft drops blank rows") {
      val d = RecipeDraft(" Soup ", Some(0), List(Ingredient("i", " "), Ingredient("j", " leek ")), tags = List("Dinner", "dinner", " "))
      assertTrue(
        Forms.tags("Dinner, slow-cooker,") == List("dinner", "slow-cooker"),
        d.tidy.title == "Soup", d.tidy.servings.isEmpty, d.tidy.ingredients.map(_.name) == List("leek"), d.tidy.tags == List("dinner"),
      )
    },
  )
