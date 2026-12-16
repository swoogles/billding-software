package com.billding.feasts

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
  private final case class Groceries(title: String, ingredients: List[Grocery], items: String, url: String) derives JsonEncoder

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
    AppTool("prepare_groceries", "Prepare checked ingredients without modifying a list. If asked to add them and Listonic MCP is connected, find the existing shared Grocery list with get_lists, check get_list for duplicates and use add_items. Ask if the list is ambiguous. Otherwise offer the link to the Listonic button.",
      List(Field("id", "Recipe ID from list_recipes.", "recipe-123"))) { (ctx, args) =>
      val id = args("id")
      for
        _ <- ZIO.fail("Choose a valid recipe ID.").unless(id.matches("[a-zA-Z0-9_-]{1,100}"))
        recipe <- ctx.json[Recipe](Request.get(recipes / id))
        items = Ingredients.toListonicItems(recipe.ingredients)
        _ <- ZIO.fail("No ingredients marked for groceries.").when(items.isEmpty)
        selected = recipe.ingredients.collect {
          case i if i.onList && Ingredients.forListonic(i).nonEmpty => Grocery(i.name, i.amount, i.unit)
        }
      yield Groceries(recipe.title, selected, items, s"${ctx.base}/recipes/$id#groceries").toJson
    },
  )
