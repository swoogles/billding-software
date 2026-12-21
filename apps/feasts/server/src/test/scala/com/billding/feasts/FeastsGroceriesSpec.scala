package com.billding.feasts

import com.billding.cookbook.Ingredient
import com.billding.list.{Groceries, ListApi, ListApp, ListStore}
import com.billding.list.Api.{Changed, GroceriesId, Piece, RecipeRemoved}
import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.LiveUpdates
import com.billding.platform.testkit.Calls.call
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

/** Feasts putting a recipe's groceries on List's Groceries, in-process, as the host runs them. */
object FeastsGroceriesSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  private val ana  = Some("ana@example.com")
  private val bill = "bill@example.com"

  private val lasagna = RecipeDraft(
    "Lasagna",
    ingredients = List(
      Ingredient("i1", "flour", Some(2), Some("cup")),
      Ingredient("i2", "yellow onion", Some(1), prep = Some("diced")),
      Ingredient("i3", "salt", onList = false),
      Ingredient("i4", "ricotta", Some(15), Some("oz")),
    ),
  )

  /** Feasts' API over its own database, with List's Groceries over List's, and List's store. */
  private def apps = for
    feasts <- TestDatabase.pool("feasts")
    list   <- TestDatabase.pool(ListApp.Schema)
    store   = ListStore(list)
    live   <- LiveUpdates.make[String, Changed]
    g       = Groceries(store, live)
  yield (Api(RecipeStore(feasts), None, ZIO.some(g)).routes, store, live)

  private def status(body: String): GroceryStatus = body.fromJson[GroceryStatus].fold(e => throw RuntimeException(s"$e: $body"), identity)

  private def rows(store: ListStore) =
    store.view(GroceriesId, bill).map(_.toList.flatMap(_.sections.flatMap(_.rows)).map(r => r.name -> r.amountText).toSet)

  def spec = suite("Feasts → Groceries")(
    test("adds the chosen ingredients, merges with a hand-typed item, re-adding replaces, remove and undo") {
      ZIO.scoped(apps.flatMap { (routes, store, _) =>
        for
          made     <- call(routes, Method.POST, "/api/recipes", ana, lasagna.toJson)
          id        = made._2.fromJson[Recipe].toOption.get.id
          g         = s"/api/recipes/$id/groceries"
          before   <- call(routes, Method.GET, g, ana)
          _        <- store.add(GroceriesId, List(Piece("p1", "1 cup flour")), bill)
          // The onion's toggle was turned off, and salt was never on.
          added    <- call(routes, Method.POST, g, ana, AddGroceries(List("i1", "i4", "nope")).toJson)
          again    <- call(routes, Method.POST, g, ana, AddGroceries(List("i1", "i2", "i4")).toJson)
          onList   <- rows(store)
          view     <- store.view(GroceriesId, bill)
          removed  <- call(routes, Method.DELETE, g, ana)
          left     <- rows(store)
          undone   <- call(routes, Method.POST, s"/api/groceries/undo/${status(removed._2).removal.get}", ana)
          back     <- rows(store)
          twice    <- call(routes, Method.POST, s"/api/groceries/undo/${status(removed._2).removal.get}", ana)
          none     <- call(routes, Method.POST, g, ana, AddGroceries(Nil).toJson)
          missing  <- call(routes, Method.POST, "/api/recipes/nope/groceries", ana, AddGroceries(List("i1")).toJson)
        yield assertTrue(
          status(before._2).items == 0,
          added._1 == Status.Ok, status(added._2).items == 2,
          // Re-adding replaced Lasagna's parts: flour is still 1 (by hand) + 2, not + 4.
          status(again._2).items == 3,
          onList == Set("flour" -> "3 cups", "yellow onion" -> "1", "ricotta" -> "15 oz"),
          view.toList.flatMap(_.sections.flatMap(_.rows)).find(_.name == "flour").exists(r =>
            r.detail.contains("Lasagna") && r.recipes.map(_.title) == List("Lasagna")
          ),
          removed._1 == Status.Ok, status(removed._2).items == 0, status(removed._2).removal.isDefined,
          // The hand-typed cup of flour stays; Lasagna's rows go.
          left == Set("flour" -> "1 cup"),
          undone._1 == Status.Ok, status(undone._2).items == 3,
          back == onList,
          twice._1 == Status.NotFound,
          none._1 == Status.BadRequest,
          missing._1 == Status.NotFound,
        )
      })
    } @@ withDb,
    test("removing from List's side (the item Sheet) takes the recipe's parts and offers Undo") {
      ZIO.scoped(apps.flatMap { (feastsRoutes, store, live) =>
        val listRoutes = ListApi(store, live).routes
        for
          made    <- call(feastsRoutes, Method.POST, "/api/recipes", ana, lasagna.toJson)
          id       = made._2.fromJson[Recipe].toOption.get.id
          _       <- call(feastsRoutes, Method.POST, s"/api/recipes/$id/groceries", ana, AddGroceries(List("i1", "i2")).toJson)
          removed <- call(listRoutes, Method.DELETE, s"/api/recipes/$id", ana).map((s, b) => s -> b.fromJson[RecipeRemoved])
          status1 <- call(feastsRoutes, Method.GET, s"/api/recipes/$id/groceries", ana)
          undo    <- call(listRoutes, Method.POST, s"/api/removals/${removed._2.toOption.flatMap(_.removal).get}/undo", ana)
          status2 <- call(feastsRoutes, Method.GET, s"/api/recipes/$id/groceries", ana)
        yield assertTrue(
          removed._1 == Status.Ok,
          removed._2.exists(_.view.sections.isEmpty),
          status(status1._2).items == 0,
          undo._1 == Status.Ok,
          status(status2._2).items == 2,
        )
      })
    } @@ withDb,
    test("without List running, Groceries says so instead of failing quietly") {
      ZIO.scoped(TestDatabase.pool("feasts").flatMap { ds =>
        val routes = Api(RecipeStore(ds)).routes
        for s <- call(routes, Method.GET, "/api/recipes/abc/groceries", ana)
        yield assertTrue(s._1 == Status.ServiceUnavailable)
      })
    } @@ withDb,
  ) @@ TestAspect.sequential
