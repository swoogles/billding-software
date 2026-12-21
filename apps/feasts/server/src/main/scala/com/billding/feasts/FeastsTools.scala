package com.billding.feasts

import com.billding.cookbook.Ingredients
import com.billding.platform.hosting.AppTool
import com.billding.platform.hosting.AppTool.Field
import java.net.{URI, URLEncoder}
import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Try
import zio.*
import zio.http.*
import zio.json.*

object FeastsTools:
  private final case class Grocery(name: String, amount: Option[Double], unit: Option[String]) derives JsonEncoder
  private final case class Prepared(title: String, ingredients: List[Grocery], url: String, added: Boolean, next: String) derives JsonEncoder

  private val recipes = URL.root / "api" / "recipes"

  val all = List(
    AppTool("prepare_import", "Check for an existing recipe URL. Offer the review link for explicit paid AI import confirmation in Feasts. This tool never spends money or saves a recipe.",
      List(Field("url", "Complete recipe page URL.", "https://example.org/soup"))) { (ctx, args) =>
      val url = args("url")
      for
        _ <- ZIO.fail("Supply one complete HTTP or HTTPS recipe URL.").unless(
          url.length <= 4000 && RecipeImport.findLink(url).contains(url) &&
            Try(URI.create(url)).toOption.exists(u => u.getHost != null && u.getUserInfo == null))
        list <- ctx.json[List[Recipe]](Request.get(recipes))
      yield list.find(_.sourceUrl.exists(_.takeWhile(_ != '#') == url.takeWhile(_ != '#'))) match
        case Some(r) => Map("existing" -> r.title, "url" -> s"${ctx.base}/recipes/${r.id}").toJson
        case None => Map("reviewUrl" -> s"${ctx.base}/recipes/new?review=${URLEncoder.encode(url, UTF_8)}",
          "next" -> "Confirm paid extraction in Feasts, then review and save.").toJson
    },
    AppTool("prepare_groceries", "A recipe's checked ingredients for the family's Groceries list (in the List app). By default only prepares them and changes nothing. Set add=true only when the user asks to put them on Groceries: they go on as the recipe's, replacing what it had there, so Undo and Remove in Feasts and List still work.",
      List(Field("id", "Recipe ID from list_recipes.", "recipe-123"),
        Field("add", "true to put them on Groceries now (needs the Add to family lists permission). Omit to only prepare.", "false",
          optional = true, kind = Field.Kind.Flag)),
      permission = Some("list_add_items")) { (ctx, args) =>
      val id = args("id")
      val add = args.get("add").contains("true")
      for
        _ <- ZIO.fail("Choose a valid recipe ID.").unless(id.matches("[a-zA-Z0-9_-]{1,100}"))
        _ <- ZIO.fail("Adding to Groceries needs the Add to family lists permission: authorize this connection again and tick it.")
          .when(add && !ctx.mayWrite)
        recipe <- ctx.json[Recipe](Request.get(recipes / id))
        chosen = recipe.ingredients.filter(i => i.onList && Ingredients.forGroceries(i).nonEmpty)
        selected = chosen.map(i => Grocery(i.name, i.amount, i.unit))
        _ <- ZIO.fail("No ingredients marked for groceries.").when(selected.isEmpty)
        url = s"${ctx.base}/recipes/$id#groceries"
        result <-
          if add then
            ctx.json[GroceryStatus](Request.post(recipes / id / "groceries", Body.fromString(AddGroceries(chosen.map(_.id)).toJson)))
              .as(Prepared(recipe.title, selected, url, added = true, next = "On Groceries now. To undo, remove them on the recipe in Feasts or from one of its items in List."))
          else ZIO.succeed(Prepared(recipe.title, selected, url, added = false,
            next = if ctx.mayWrite then "Not added yet. Call again with add=true if the user wants them on Groceries."
                   else "Not added. Offer the recipe link, whose Add to Groceries button adds them."))
      yield result.toJson
    },
  )
