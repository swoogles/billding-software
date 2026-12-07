package com.billding.feasts

import zio.test.*

object RecipeImportSpec extends ZIOSpecDefault:
  private def ids() =
    var n = 0
    () => { n += 1; s"id$n" }

  def spec = suite("RecipeImport")(
    test("reads a fenced reply, keeping step uses when a row is skipped") {
      val reply =
        """Here you go:
          |```json
          |{"title": "Chili", "servings": "6",
          | "ingredients": [{"amount": 2, "unit": "pounds", "name": "ground beef"}, {"name": ""},
          |                 {"amount": "1 1/2", "name": "onion", "prep": "diced"}, {"name": "salt", "onList": false, "unit": "dash"}],
          | "steps": [{"text": "1. Brown the beef\nwith the onion.", "uses": [0, 2]}, {"text": ""}],
          | "tags": ["Dinner", "chili"]}
          |```""".stripMargin
      val Right(RecipeImport.Imported(d, warnings)) = RecipeImport.parse(reply, ids()): @unchecked
      assertTrue(
        d.title == "Chili",
        d.servings.contains(6),
        d.ingredients.map(_.name) == List("ground beef", "onion", "salt"),
        d.ingredients.head.unit.contains("lb"),
        d.ingredients(1).amount.contains(1.5),
        !d.ingredients(2).onList,
        d.steps.map(_.text) == List("Brown the beef with the onion."),
        d.steps.head.uses == List(d.ingredients(0).id, d.ingredients(1).id),
        d.tags == List("dinner", "chili"),
        warnings.size == 3,
      )
    },
    test("spots an unavailable page and rejects junk") {
      assertTrue(
        RecipeImport.unavailable("""{"unavailable": "needs a subscription"}""").contains("needs a subscription"),
        RecipeImport.unavailable("""{"title": "x"}""").isEmpty,
        RecipeImport.parse("sorry, no", ids()).isLeft,
        RecipeImport.parse("""{"title": "Empty"}""", ids()).isLeft,
      )
    },
    test("finds the link in shared text") {
      assertTrue(
        RecipeImport.findLink("Try this! https://example.com/chili?x=1).").contains("https://example.com/chili?x=1"),
        RecipeImport.findLink("no link").isEmpty,
      )
    },
  )
