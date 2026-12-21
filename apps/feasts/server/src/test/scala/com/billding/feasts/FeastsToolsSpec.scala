package com.billding.feasts

import com.billding.cookbook.Ingredient
import com.billding.platform.hosting.AppTool
import zio.*
import zio.http.Method
import zio.json.*
import zio.test.*

object FeastsToolsSpec extends ZIOSpecDefault:
  def spec = suite("Feasts tools")(
    test("only reads the cookbook, checks duplicates, and prepares review and grocery links") {
      val recipe = Recipe("r1", "Soup", ingredients = List(Ingredient("a", "Carrots", Some(2.5), Some("lb"), prep = Some("diced")), Ingredient("b", "Salt", onList = false)),
        sourceUrl = Some("https://example.org/soup"))
      val ctx = AppTool.Context("https://feasts.example", req =>
        if req.method != Method.GET then ZIO.fail("unexpected paid call")
        else req.path.encode match
          case "/api/recipes" => ZIO.succeed(List(recipe).toJson)
          case "/api/recipes/r1" => ZIO.succeed(recipe.toJson)
          case _ => ZIO.fail("unexpected request"))
      for
        found <- FeastsTools.all.head.run(ctx, Map("url" -> "https://example.org/soup#steps"))
        review <- FeastsTools.all.head.run(ctx, Map("url" -> "https://example.org/rice?a=1&b=2"))
        list <- FeastsTools.all.last.run(ctx, Map("id" -> "r1"))
      yield assertTrue(found.contains("existing"), !found.contains("reviewUrl"),
        review.contains("/recipes/new?review="), review.contains("%26"), !review.contains("?link="),
        list.contains("#groceries"), list.contains("Carrots"), !list.contains("Salt"), !list.contains("diced"),
        list.contains("\"amount\":2.5"), list.contains("\"unit\":\"lb\""), list.contains("\"added\":false"))
    },
    test("prepare_groceries adds only with add=true, only with the permission, and only the checked ingredients") {
      val recipe = Recipe("r1", "Soup", ingredients = List(Ingredient("a", "Carrots", Some(2.5), Some("lb")), Ingredient("b", "Salt", onList = false)))
      val posted = Unsafe.unsafe(implicit u => Ref.unsafe.make(List.empty[String]))
      def ctx(mayWrite: Boolean) = AppTool.Context("https://feasts.example", req =>
        req.method match
          case Method.GET => ZIO.succeed(recipe.toJson)
          case _ => req.body.asString.orElseFail("no body").flatMap(b => posted.update(_ :+ s"${req.path.encode} $b"))
            .as(GroceryStatus(1).toJson),
        mayWrite)
      val tool = FeastsTools.all.last
      for
        refused <- tool.run(ctx(false), Map("id" -> "r1", "add" -> "true")).flip
        prepared <- tool.run(ctx(true), Map("id" -> "r1", "add" -> "false"))
        added <- tool.run(ctx(true), Map("id" -> "r1", "add" -> "true"))
        calls <- posted.get
      yield assertTrue(refused.contains("Add to family lists"), prepared.contains("add=true"), added.contains("\"added\":true"),
        calls == List("""/api/recipes/r1/groceries {"ingredients":["a"]}"""), tool.permission.contains("list_add_items"), !tool.writes)
    },
  )
