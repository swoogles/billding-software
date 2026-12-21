package com.billding.feasts

import com.billding.cookbook.Ingredient
import zio.test.*

object SearchSpec extends ZIOSpecDefault:
  def spec = suite("Search")(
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
