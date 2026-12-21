package com.billding.list

import com.billding.list.Api.*
import com.billding.platform.db.TestDatabase
import com.billding.platform.testkit.Calls.call
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

object ListSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  private val ana  = Some("ana@example.com")
  private val bill = Some("bill@example.com")
  private val G    = GroceriesId

  private def app = TestDatabase.pool(ListApp.Schema).flatMap(ListApp.build)

  private def view(body: String): ListView = body.fromJson[ListView].fold(e => throw RuntimeException(s"$e: $body"), identity)
  private def rows(v: ListView): List[Row] = v.sections.flatMap(_.rows)

  private def add(r: Routes[Any, Response], pieces: (String, String)*)(as: Option[String] = ana) =
    call(r, Method.POST, s"/api/lists/$G/items", as, AddItems(pieces.map(Piece(_, _)).toList).toJson).map((s, b) => (s, view(b)))

  def spec = suite("List")(
    suite("reading what's typed")(
      test("amount, unit and name come apart, and the key is the name normalized") {
        val flour = Entry.parse("2 cups Flour")
        val milk  = Entry.parse("1 gallon milk")
        val eggs  = Entry.parse("12 eggs")
        assertTrue(
          flour == Entry("Flour", "flour", Some(2), Some("cup")),
          milk.unit.contains("gallon"), milk.name == "milk",
          eggs.amount.contains(12), eggs.unit.isEmpty, eggs.key == "egg",
          Entry.key("Ripe Tomatoes ") == "ripe tomato", Entry.key("Jalapeños") == "jalapeno",
          Entry.parse("2").name == "2",
        )
      },
      test("sections are guessed from the words, longest phrase first") {
        assertTrue(
          SectionGuess.guess("banana") == "Produce",
          SectionGuess.guess("peanut butter") == "Pantry",
          SectionGuess.guess("butter") == "Dairy & Eggs",
          SectionGuess.guess("ice cream") == "Frozen",
          SectionGuess.guess("paper towel") == "Household",
          SectionGuess.guess("ground cinnamon") == "Pantry",
          SectionGuess.guess("tortilla chip") == "Snacks",
          SectionGuess.guess("frozen pea") == "Frozen",
          SectionGuess.guess("widget") == "Other",
        )
      },
      test("Claude can read Groceries (list_get_items)") {
        assertTrue(ListApp.agentReads.map(_.name) == List("get_items"))
      },
      test("the page is the app's") {
        for body <- ListApp.web.page.body.asString
        yield assertTrue(body.contains("<title>List</title>"))
      },
    ),
    suite("on the database")(
      test("Groceries is there, and the same pieces twice merge into one row") {
        ZIO.scoped(app.flatMap { r =>
          for
            lists  <- call(r, Method.GET, "/api/lists", ana).map(_._2.fromJson[List[ListSummary]])
            first  <- add(r, "p1" -> "2 cups flour", "p2" -> "milk")()
            second <- add(r, "p3" -> "1 cup flour")(bill)
            replay <- add(r, "p3" -> "1 cup flour")(bill)
            flour   = rows(second._2).filter(_.name == "flour")
          yield assertTrue(
            lists.exists(_.exists(l => l.id == G && l.groceries && l.name == "Groceries")),
            first._1 == Status.Ok,
            rows(first._2).map(_.name).toSet == Set("flour", "milk"),
            flour.size == 1,
            flour.head.amountText == "3 cups",
            flour.head.section == "Pantry",
            rows(replay._2).find(_.name == "flour").map(_.amountText).contains("3 cups"),
            // Bill sees that Ana added it; Ana doesn't see herself named.
            flour.head.detail == "3 cups · Ana",
            second._2.sections.map(_.name) == List("Dairy & Eggs", "Pantry"),
          )
        })
      } @@ withDb,
      test("two quick adds of the same thing still make one row") {
        ZIO.scoped(app.flatMap { r =>
          for
            _    <- ZIO.foreachParDiscard(1 to 6)(i => add(r, s"q$i" -> "1 cup sugar")())
            last <- call(r, Method.GET, s"/api/lists/$G", ana).map(b => view(b._2))
          yield assertTrue(rows(last).map(r => r.name -> r.amountText) == List("sugar" -> "6 cups"))
        })
      } @@ withDb,
      test("a section someone picks is remembered for that name") {
        ZIO.scoped(app.flatMap { r =>
          for
            v1    <- add(r, "a1" -> "tortilla chips")()
            id     = rows(v1._2).head.id
            moved <- call(r, Method.PUT, s"/api/items/$id", ana, ItemEdit(section = Some("Bakery"), note = Some("the blue bag")).toJson)
            _     <- call(r, Method.DELETE, s"/api/items/$id", ana)
            again <- add(r, "a2" -> "Tortilla Chips")()
            bad   <- call(r, Method.PUT, s"/api/items/$id", ana, ItemEdit(section = Some("Garage")).toJson)
          yield assertTrue(
            rows(v1._2).head.section == "Snacks",
            rows(view(moved._2)).head.section == "Bakery",
            rows(view(moved._2)).head.note == "the blue bag",
            rows(again._2).head.section == "Bakery",
            bad._1 == Status.BadRequest,
          )
        })
      } @@ withDb,
      test("check, uncheck, and a checked item makes a new line instead of merging") {
        ZIO.scoped(app.flatMap { r =>
          for
            v1      <- add(r, "c1" -> "2 lemons")()
            id       = rows(v1._2).head.id
            checked <- call(r, Method.POST, s"/api/items/$id/check", ana).map(b => view(b._2))
            twice   <- call(r, Method.POST, s"/api/items/$id/check", ana).map(b => view(b._2))
            more    <- add(r, "c2" -> "1 lemon")()
            un      <- call(r, Method.POST, s"/api/items/$id/uncheck", ana).map(b => view(b._2))
          yield assertTrue(
            rows(checked).head.checked, checked.checked == 1, checked.list.open == 0,
            twice.checked == 1,
            rows(more._2).size == 2,
            rows(un).forall(!_.checked),
          )
        })
      } @@ withDb,
      test("delete and restore") {
        ZIO.scoped(app.flatMap { r =>
          for
            v1       <- add(r, "d1" -> "bananas", "d2" -> "bread")()
            id        = rows(v1._2).find(_.name == "bananas").get.id
            deleted  <- call(r, Method.DELETE, s"/api/items/$id", ana).map(b => view(b._2))
            restored <- call(r, Method.POST, s"/api/items/$id/restore", ana).map(b => view(b._2))
            missing  <- call(r, Method.DELETE, "/api/items/nope", ana)
          yield assertTrue(
            rows(deleted).map(_.name) == List("bread"),
            rows(restored).map(_.name).toSet == Set("bananas", "bread"),
            missing._1 == Status.NotFound,
          )
        })
      } @@ withDb,
      test("a trip: start at a store, Done shopping moves checked items to history, and Undo brings them back") {
        ZIO.scoped(app.flatMap { r =>
          for
            v1      <- add(r, "t1" -> "milk", "t2" -> "eggs", "t3" -> "apples")()
            ids      = rows(v1._2).map(x => x.name -> x.id).toMap
            started <- call(r, Method.POST, s"/api/lists/$G/trip", ana, StartTrip("trip1", "Clark's Market").toJson).map(b => view(b._2))
            _       <- call(r, Method.POST, s"/api/items/${ids("eggs")}/check", ana)
            _       <- call(r, Method.POST, s"/api/items/${ids("milk")}/check", ana)
            done    <- call(r, Method.POST, s"/api/lists/$G/done", ana).map(_._2.fromJson[Done])
            stores  <- call(r, Method.GET, "/api/stores", ana).map(_._2.fromJson[List[String]])
            hints   <- call(r, Method.GET, "/api/suggestions", ana).map(_._2.fromJson[List[String]])
            undone  <- call(r, Method.POST, s"/api/trips/${done.toOption.get.tripId}/undo", ana).map(b => view(b._2))
            again   <- call(r, Method.POST, s"/api/lists/$G/done", ana).map(_._2.fromJson[Done])
          yield assertTrue(
            started.trip.flatMap(_.store).contains("Clark's Market"),
            done.exists(d => d.count == 2 && rows(d.view).map(_.name) == List("apples") && d.view.trip.isEmpty),
            stores == Right(List("Clark's Market")),
            hints.exists(h => Set("milk", "eggs", "apples").subsetOf(h.toSet)),
            rows(undone).count(_.checked) == 2,
            undone.trip.flatMap(_.store).contains("Clark's Market"),
            again.exists(_.count == 2),
          )
        })
      } @@ withDb,
      test("Done shopping with no trip started still keeps the history") {
        ZIO.scoped(app.flatMap { r =>
          for
            v1   <- add(r, "n1" -> "coffee")()
            _    <- call(r, Method.POST, s"/api/items/${rows(v1._2).head.id}/check", ana)
            done <- call(r, Method.POST, s"/api/lists/$G/done", ana).map(_._2.fromJson[Done])
            back <- call(r, Method.POST, s"/api/trips/${done.toOption.get.tripId}/undo", ana).map(b => view(b._2))
          yield assertTrue(done.exists(_.count == 1), rows(back).head.checked, back.trip.isEmpty)
        })
      } @@ withDb,
      test("replayed writes (the phone's Outbox) change nothing more: adding, Done shopping, removing a recipe") {
        ZIO.scoped(app.flatMap { r =>
          for
            v1      <- add(r, "o1" -> "tea", "o2" -> "jam")()
            twice   <- add(r, "o1" -> "tea", "o2" -> "jam")()
            _       <- call(r, Method.POST, "/api/items/o1/check", ana)
            done    <- call(r, Method.POST, s"/api/lists/$G/done", ana, DoneShopping(Some("phone-trip")).toJson).map(_._2.fromJson[Done])
            replay  <- call(r, Method.POST, s"/api/lists/$G/done", ana, DoneShopping(Some("phone-trip")).toJson).map(_._2.fromJson[Done])
            undone  <- call(r, Method.POST, "/api/trips/phone-trip/undo", ana).map(b => view(b._2))
            removed <- call(r, Method.DELETE, "/api/recipes/nothing-here?removal=rm1", ana).map(_._2.fromJson[RecipeRemoved])
          yield assertTrue(
            rows(twice._2).map(_.name).sorted == List("jam", "tea"),
            done.exists(d => d.tripId == "phone-trip" && d.count == 1),
            replay.exists(d => d.tripId == "phone-trip" && d.count == 0),
            rows(undone).find(_.name == "tea").exists(_.checked),
            removed.exists(_.removal.isEmpty),
          )
        })
      } @@ withDb,
      test("Groceries can't be deleted, renamed or archived; other lists can") {
        ZIO.scoped(app.flatMap { r =>
          for
            del     <- call(r, Method.DELETE, s"/api/lists/$G", ana)
            rename  <- call(r, Method.PUT, s"/api/lists/$G", ana, Rename("Food").toJson)
            archive <- call(r, Method.POST, s"/api/lists/$G/archive", ana)
            made    <- call(r, Method.POST, "/api/lists", ana, NewList("xmas", "Christmas").toJson).map(b => view(b._2))
            renamed <- call(r, Method.PUT, "/api/lists/xmas", ana, Rename("Christmas gifts").toJson).map(b => view(b._2))
            gone    <- call(r, Method.DELETE, "/api/lists/xmas", ana).map(b => view(b._2))
            lists   <- call(r, Method.GET, "/api/lists", ana).map(_._2.fromJson[List[ListSummary]])
          yield assertTrue(
            del._1 == Status.BadRequest, rename._1 == Status.BadRequest, archive._1 == Status.BadRequest,
            made.list.name == "Christmas", !made.list.groceries,
            renamed.list.name == "Christmas gifts",
            gone.list.archived,
            lists.exists(_.map(_.id) == List(G, "xmas")),
          )
        })
      } @@ withDb,
      test("a recipe's groceries merge in, re-adding replaces them, and removing takes only its parts") {
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          val s = ListStore(ds)
          for
            _       <- s.add(G, List(Piece("r1", "1 cup flour")), "bill@example.com")
            _       <- s.addRecipe("lasagna", "Lasagna", List("2 cups flour", "1 onion").map(Entry.parse), "ana@example.com")
            _       <- s.addRecipe("lasagna", "Lasagna", List("2 cups flour", "1 onion").map(Entry.parse), "ana@example.com")
            withIt  <- s.view(G, "bill@example.com").map(_.toList.flatMap(rows))
            status  <- s.recipeStatus("lasagna")
            removal <- s.removeRecipe("lasagna", Some("rm-lasagna"))
            without <- s.view(G, "bill@example.com").map(_.toList.flatMap(rows))
            replay  <- s.removeRecipe("lasagna", Some("rm-lasagna"))
          yield assertTrue(
            withIt.map(r => r.name -> r.amountText).toSet == Set("flour" -> "3 cups", "onion" -> "1"),
            withIt.find(_.name == "flour").exists(_.detail == "3 cups · Lasagna"),
            status == 2,
            without.map(r => r.name -> r.amountText) == List("flour" -> "1 cup"),
            removal.contains("rm-lasagna"), replay.contains("rm-lasagna"),
          )
        })
      } @@ withDb,
      test("strangers get nothing") {
        ZIO.scoped(app.flatMap { r =>
          for anon <- call(r, Method.GET, s"/api/lists/$G", None)
          yield assertTrue(anon._1 == Status.Unauthorized)
        })
      } @@ withDb,
    ),
  )
