package com.billding.list

import com.billding.list.Api.*
import com.billding.platform.testkit.TestDatabase
import com.billding.platform.push.{Pusher, PushSubscriptions, Vault}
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

  private def app = TestDatabase.pool(ListApp.Schema).flatMap(ListApp.build(_))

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
      test("tomatoes off the shelf are Pantry; fresh ones are Produce") {
        val shelf = List("crushed tomatoes", "diced tomatoes", "canned tomatoes", "tomato paste", "tomato sauce", "jarred tomatoes",
          "San Marzano tomatoes", "sun-dried tomatoes", "fire roasted diced tomatoes")
        assertTrue(
          shelf.map(t => t -> SectionGuess.guess(Entry.parse(t).key)).filterNot(_._2 == "Pantry") == Nil,
          SectionGuess.guess(Entry.parse("2 crushed tomatoes").key) == "Pantry",
          SectionGuess.guess(Entry.parse("1 can diced tomatoes").key) == "Pantry",
          SectionGuess.guess(Entry.parse("roma tomatoes").key) == "Produce",
          SectionGuess.guess(Entry.parse("cherry tomatoes").key) == "Produce",
          SectionGuess.guess("tomato") == "Produce",
        )
      },
      test("a trip's lesson: sections by first check-off, 0 to 1; unseen sections follow their fixed neighbour") {
        val lesson = Walk.ranks(List("Dairy & Eggs", "Dairy & Eggs", "Produce", "Pantry", "Produce"))
        val pos    = Walk.positions(Map("Dairy & Eggs" -> 0.0, "Produce" -> 1.0))
        def row(name: String, section: String, aisle: Option[Int] = None) =
          Row(name, name, "", "", Nil, "", "", section, checked = false, aisle = aisle)
        val walk = Walk.groups(
          List(row("apple", "Produce"), row("crackers", "Snacks", Some(9)), row("beans", "Pantry", Some(3)),
            row("rice", "Pantry", Some(9)), row("milk", "Dairy & Eggs"), row("soap", "Household")),
          Map("Produce" -> 0.0, "Pantry" -> 0.5, "Snacks" -> 0.4, "Dairy & Eggs" -> 1.0),
          byAisle = true,
        )
        assertTrue(
          lesson == List("Dairy & Eggs" -> 0.0, "Produce" -> 0.5, "Pantry" -> 1.0),
          Walk.ranks(List("Produce", "Produce")) == Nil,
          // Bakery follows Produce (its fixed neighbour); Frozen follows Dairy & Eggs.
          pos("Dairy & Eggs") < pos("Produce"), pos("Produce") < pos("Bakery"), pos("Bakery") < pos("Meat & Seafood"),
          pos("Dairy & Eggs") < pos("Frozen"), pos("Frozen") < pos("Produce"),
          // Aisles in number order, slotted into the walk (Aisle 9 can't come before Aisle 3);
          // unseen Household follows Snacks, the nearest learned section before it.
          walk.map(_.name) == List("Produce", "Household", "Aisle 3", "Aisle 9", "Dairy & Eggs"),
          walk.find(_.name == "Aisle 9").map(_.rows.map(_.name)).contains(List("crackers", "rice")),
          Walk.groups(List(row("beans", "Pantry", Some(3))), Map.empty, byAisle = false).map(_.name) == List("Pantry"),
        )
      },
      test("Claude can list the lists, read one, and add only with its write permission") {
        assertTrue(ListApp.agentReads.map(_.name) == List("lists"),
          ListApp.agentTools.map(t => t.name -> t.writes) == List("get_items" -> false, "add_items" -> true))
      },
      test("shared text is cut like the add bar, with bullets, dashes, boxes and list numbers gone") {
        assertTrue(
          Api.split("2 cups flour\n• eggs, milk") == List("2 cups flour", "eggs", "milk"),
          Api.split("Shopping\r\n- [ ] butter\n* 1 1/2 cups sugar\n▢ 3 lemons\n☐ salt\n1. olive oil\n\n  ,  ") ==
            List("Shopping", "butter", "1 1/2 cups sugar", "3 lemons", "salt", "olive oil"),
          Api.split("- [x] 1.5 lb chicken\nhttps://example.com/recipe") == List("1.5 lb chicken"),
          Api.split("milk, 2 cups flour") == List("milk", "2 cups flour"),
        )
      },
      test("Android's share sheet opens List: share_target in the manifest, and /share is the page") {
        for body <- ListApp.web.routes.runZIO(Request.get(URL.root / "manifest.webmanifest")).flatMap(_.body.asString)
        yield assertTrue(body.contains("share_target"), body.contains("\"/share\""))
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
      test("parse reads shared pieces the way an add would, without adding anything") {
        ZIO.scoped(app.flatMap { r =>
          for
            v1     <- add(r, "p1" -> "tortilla chips")()
            _      <- call(r, Method.PUT, s"/api/items/${rows(v1._2).head.id}", ana, ItemEdit(section = Some("Bakery")).toJson)
            parsed <- call(r, Method.POST, "/api/parse", ana, ParseRequest(List("2 cups flour", "eggs", "Tortilla Chips", "1 gallon milk")).toJson)
            read    = parsed._2.fromJson[List[Parsed]].fold(e => throw RuntimeException(s"$e: ${parsed._2}"), identity)
            after  <- call(r, Method.GET, s"/api/lists/$G", ana).map(b => view(b._2))
            tooMany <- call(r, Method.POST, "/api/parse", ana, ParseRequest(List.fill(MaxPieces + 1)("x")).toJson)
            anon   <- call(r, Method.POST, "/api/parse", None, ParseRequest(List("eggs")).toJson)
          yield assertTrue(
            parsed._1 == Status.Ok,
            read.map(p => (p.text, p.name, p.amount, p.section)) == List(
              ("2 cups flour", "flour", "2 cups", "Pantry"),
              ("eggs", "eggs", "", "Dairy & Eggs"),
              ("Tortilla Chips", "Tortilla Chips", "", "Bakery"), // someone's earlier pick wins
              ("1 gallon milk", "milk", "1 gal", "Dairy & Eggs"),
            ),
            rows(after).map(_.name) == List("tortilla chips"),
            tooMany._1 == Status.BadRequest,
            anon._1 == Status.Unauthorized,
          )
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
            hints   <- call(r, Method.GET, s"/api/lists/$G/suggestions", ana).map(_._2.fromJson[List[String]])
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
      test("any change to a list, by whatever wrote the tables, changes what looking at it says; reading it or changing another doesn't") {
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          val store = ListStore(ds)
          def sql(s: String) = ZIO.attemptBlocking { val c = ds.getConnection; try c.createStatement.executeUpdate(s) finally c.close() }
          def differs(change: Task[Any]) = store.look(G).zipWith(change *> store.look(G))(_ != _)
          for
            r        <- ListApp.build(ds)
            _        <- add(r, "w1" -> "milk", "w2" -> "eggs")()
            _        <- store.createList("other", "Other")
            checked  <- differs(sql("UPDATE items SET checked = true, checked_at = now() WHERE id = 'w1'"))
            removed  <- differs(sql("UPDATE items SET deleted_at = now() WHERE id = 'w2'"))
            amount   <- differs(sql("INSERT INTO parts (id, item_id, source, added_by, amount) VALUES ('w3', 'w1', 'manual', 'bo@example.com', 2)"))
            renamed  <- differs(sql(s"UPDATE lists SET name = 'Food' WHERE id = '$G'"))
            trip     <- differs(sql(s"INSERT INTO trips (id, list_id, started_by) VALUES ('w4', '$G', 'bo@example.com')"))
            read     <- differs(call(r, Method.GET, s"/api/lists/$G", ana))
            other    <- differs(store.add("other", List(Piece("w5", "tea")), "bo@example.com"))
            missing  <- store.look("nope")
          yield assertTrue(checked, removed, amount, renamed, trip, !read, !other, missing.isEmpty)
        })
      } @@ withDb,
      test("suggestions are the list's own: gifts never come up for groceries, nor groceries for gifts, even once put away") {
        ZIO.scoped(app.flatMap { r =>
          def hints(list: String) = call(r, Method.GET, s"/api/lists/$list/suggestions", ana).map(_._2.fromJson[List[String]].map(_.toSet))
          for
            _      <- call(r, Method.POST, "/api/lists", ana, NewList("bday", "Birthday", Kind.Gifts).toJson)
            _      <- call(r, Method.POST, "/api/lists/bday/items", ana, AddItems(List(Piece("s1", "Ana: scarf"), Piece("s2", "lego"))).toJson)
            _      <- add(r, "s3" -> "2 cups milk")()
            _      <- call(r, Method.POST, "/api/items/s1/check", ana)
            _      <- call(r, Method.POST, "/api/lists/bday/done", ana)
            gifts  <- hints("bday")
            food   <- hints(G)
          yield assertTrue(gifts == Right(Set("scarf", "lego")), food == Right(Set("milk")))
        })
      } @@ withDb,
      test("suggesting while typing: the last piece, whole words, amounts and people kept") {
        val known = List("tortilla chips", "flour", "chicken, diced", "Milk", "milk chocolate")
        def names(typed: String)  = Api.suggest(typed, known).map(_.name)
        def pieces(typed: String) = Api.suggest(typed, known).map(_.pieces)
        assertTrue(
          names("ch") == List("chicken, diced", "tortilla chips", "milk chocolate"),
          names("MILK") == List("milk chocolate"),
          names("ilk") == Nil,
          names("") == Nil,
          names("milk, ") == Nil,
          names("2 ") == Nil,
          pieces("eggs, 2 cups fl") == List(List("eggs", "2 cups flour")),
          pieces("½ cup fl") == List(List("½ cup flour")),
          pieces("Ana: tor") == List(List("Ana: tortilla chips")),
          pieces("chick") == List(List("chicken, diced")),
        )
      },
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
      test("store order is learned from trips (averaged), and Undo of Done shopping takes the lesson back") {
        ZIO.scoped(app.flatMap { r =>
          def trip(id: String, store: String, order: List[String]) =
            for
              v   <- add(r, order.map(n => s"$id-$n" -> n)*)()
              ids  = rows(v._2).map(x => x.name -> x.id).toMap
              _   <- call(r, Method.POST, s"/api/lists/$G/trip", ana, StartTrip(id, store).toJson)
              _   <- ZIO.foreachDiscard(order)(n => call(r, Method.POST, s"/api/items/${ids(n)}/check", ana))
              d   <- call(r, Method.POST, s"/api/lists/$G/done", ana).map(_._2.fromJson[Done].toOption.get)
            yield d
          def headings = call(r, Method.GET, s"/api/lists/$G", ana).map(b => view(b._2)).map(v => v.store -> v.sections.map(_.name))
          for
            fresh  <- add(r, "x1" -> "milk", "x2" -> "apples", "x3" -> "bread", "x4" -> "flour")().map(_._2.sections.map(_.name))
            _      <- ZIO.foreachDiscard(List("x1", "x2", "x3", "x4"))(id => call(r, Method.DELETE, s"/api/items/$id", ana))
            // Checked off: Dairy, Pantry, Produce; then Pantry, Dairy, Produce; then Dairy, Pantry, Produce.
            _      <- trip("ta", "Clark's Market", List("milk", "flour", "apples"))
            _      <- trip("tb", "Clark's Market", List("flour", "milk", "apples"))
            last   <- trip("tc", "Clark's Market", List("milk", "flour", "apples"))
            _      <- add(r, "y1" -> "milk", "y2" -> "apples", "y3" -> "flour", "y4" -> "bread")()
            after  <- headings
            undone <- call(r, Method.POST, s"/api/trips/${last.tripId}/undo", ana)
            _      <- call(r, Method.POST, s"/api/lists/$G/trip", ana, StartTrip("tc", "Other Store").toJson)
            other  <- headings
          yield assertTrue(
            fresh == List("Produce", "Bakery", "Dairy & Eggs", "Pantry"),
            // Dairy (0, .5, 0 → .17), Pantry (.5, 0, .5 → .33), Produce (1); unseen Bakery follows Produce.
            after == (Some("Clark's Market") -> List("Dairy & Eggs", "Pantry", "Produce", "Bakery")),
            undone._1 == Status.Ok,
            // A store with nothing learned walks the fixed order.
            other == (Some("Other Store") -> List("Produce", "Bakery", "Dairy & Eggs", "Pantry")),
          )
        })
      } @@ withDb,
      test("Undo of Done shopping leaves the store's order exactly as before") {
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          val s = ListStore(ds)
          val me = "ana@example.com"
          def order = ZIO.attemptBlocking {
            val c = ds.getConnection()
            try
              val rs = c.createStatement().executeQuery("SELECT section, avg_rank, samples FROM store_orders ORDER BY section")
              val b  = List.newBuilder[(String, Double, Int)]
              while rs.next() do b += ((rs.getString(1), math.rint(rs.getDouble(2) * 1000) / 1000, rs.getInt(3)))
              b.result()
            finally c.close()
          }
          def shop(trip: String, names: List[String]) =
            for
              _ <- s.add(G, names.map(n => Piece(s"$trip-$n", n)), me)
              _ <- s.startTrip(G, trip, "Clark's Market", me)
              _ <- ZIO.foreachDiscard(names)(n => s.setChecked(s"$trip-$n", true, me))
              d <- s.done(G, me)
            yield d.toOption.get._1
          for
            _      <- s.addStore("Clark's Market", me)
            _      <- shop("t1", List("milk", "apples"))
            before <- order
            t2     <- shop("t2", List("apples", "flour", "milk"))
            mid    <- order
            _      <- s.undoDone(t2)
            after  <- order
          yield assertTrue(
            before == List(("Dairy & Eggs", 0.0, 1), ("Produce", 1.0, 1)),
            mid == List(("Dairy & Eggs", 0.5, 2), ("Pantry", 0.5, 1), ("Produce", 0.5, 2)),
            after == before,
          )
        })
      } @@ withDb,
      test("aisles: the server says when to ask, locked items sort under their aisle during a trip, Skip is remembered at that store") {
        ZIO.scoped(app.flatMap { r =>
          for
            v1      <- add(r, "a1" -> "crushed tomatoes", "a2" -> "apples", "a3" -> "milk")()
            ids      = rows(v1._2).map(x => x.name -> x.id).toMap
            noTrip   = rows(v1._2).forall(!_.askAisle)
            started <- call(r, Method.POST, s"/api/lists/$G/trip", ana, StartTrip("ta", "Clark's Market").toJson).map(b => view(b._2))
            _       <- call(r, Method.POST, s"/api/items/${ids("crushed tomatoes")}/check", ana)
            locked  <- call(r, Method.PUT, s"/api/items/${ids("crushed tomatoes")}/aisle", ana, SetAisle("Clark's Market", Some(7)).toJson).map(b => view(b._2))
            again   <- call(r, Method.PUT, s"/api/items/${ids("crushed tomatoes")}/aisle", ana, SetAisle("CLARK'S MARKET", Some(7)).toJson).map(b => view(b._2))
            skipped <- call(r, Method.POST, s"/api/items/${ids("apples")}/skip-aisle", ana, SkipAisle("clark's market").toJson).map(b => view(b._2))
            replay  <- call(r, Method.POST, s"/api/items/${ids("apples")}/skip-aisle", ana, SkipAisle("Clark's Market").toJson)
            bad     <- call(r, Method.PUT, s"/api/items/${ids("milk")}/aisle", ana, SetAisle("Clark's Market", Some(0)).toJson)
            _       <- call(r, Method.POST, s"/api/items/${ids("apples")}/check", ana)
            done    <- call(r, Method.POST, s"/api/lists/$G/done", ana).map(_._2.fromJson[Done].toOption.get)
            // Next time: tomatoes are known and apples were skipped, so neither is asked again there.
            v2      <- add(r, "b1" -> "crushed tomatoes", "b2" -> "apples")()
            planned  = v2._2
            next    <- call(r, Method.POST, s"/api/lists/$G/trip", ana, StartTrip("tb", "Clark's Market").toJson).map(b => view(b._2))
            unlock  <- call(r, Method.PUT, "/api/items/b1/aisle", ana, SetAisle("Clark's Market", None).toJson).map(b => view(b._2))
            // A skipped item can still get an aisle from its Sheet, which clears the skip.
            later   <- call(r, Method.PUT, "/api/items/b2/aisle", ana, SetAisle("Clark's Market", Some(1)).toJson).map(b => view(b._2))
            cleared <- call(r, Method.PUT, "/api/items/b2/aisle", ana, SetAisle("Clark's Market", None).toJson).map(b => view(b._2))
            elsewhere <- call(r, Method.POST, s"/api/lists/$G/trip", ana, StartTrip("tb", "Other Store").toJson).map(b => view(b._2))
          yield
            def ask(v: ListView) = rows(v).map(x => x.name -> x.askAisle).toMap
            assertTrue(
              noTrip,
              ask(started) == Map("crushed tomatoes" -> true, "apples" -> true, "milk" -> true),
              // Nothing learned yet: the fixed walk, Aisle 7 where its Pantry item would be.
              locked.sections.map(_.name) == List("Produce", "Dairy & Eggs", "Aisle 7"),
              locked.sections.find(_.name == "Aisle 7").exists(_.rows.map(x => (x.name, x.aisle, x.askAisle, x.section)) == List(("crushed tomatoes", Some(7), false, "Pantry"))),
              again.sections == locked.sections,
              ask(skipped) == Map("crushed tomatoes" -> false, "apples" -> false, "milk" -> true),
              replay._1 == Status.Ok,
              bad._1 == Status.BadRequest,
              done.count == 2,
              // No trip: the last store's aisles show in the detail, under the usual sections, and nothing asks.
              planned.store.contains("Clark's Market"),
              // That trip taught Clark's: Pantry (the tomatoes) before Produce; Dairy follows Produce.
              planned.sections.map(_.name) == List("Pantry", "Produce", "Dairy & Eggs"),
              rows(planned).find(_.name == "crushed tomatoes").exists(x => x.detail == "Aisle 7" && !x.askAisle),
              ask(next) == Map("crushed tomatoes" -> false, "apples" -> false, "milk" -> true),
              ask(unlock)("crushed tomatoes"), !unlock.sections.exists(_.name.startsWith("Aisle")),
              rows(later).find(_.name == "apples").exists(_.aisle.contains(1)), later.sections.exists(_.name == "Aisle 1"),
              ask(cleared)("apples"),
              // Another store knows nothing of Clark's skips.
              ask(elsewhere) == Map("crushed tomatoes" -> true, "apples" -> true, "milk" -> true),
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
    suite("the someone's-shopping heads-up")(
      test("starting a trip pushes once to the others who have it on, never the starter, and off is respected") {
        val apple = "https://web.push.apple.com/"
        ZIO.scoped(TestDatabase.pool(ListApp.Schema).flatMap { ds =>
          val vault = Vault(new Array[Byte](32))
          for
            sent    <- Queue.unbounded[String]
            subs     = PushSubscriptions(ds, "list", vault)
            heads    = HeadsUp("test-key", Pusher(subs, e => sent.offer(e).unit, "list"), who => ZIO.succeed(who != "gone@example.com"))
            r       <- ListApp.buildWith(ds, Some(heads), _ => ZIO.succeed(true))
            cy       = Some("cy@example.com")
            off     <- call(r, Method.GET, "/api/push", ana)
            key     <- call(r, Method.GET, "/api/push/key", ana)
            bad     <- call(r, Method.PUT, "/api/push", ana, PushEndpoint("https://evil.example.com/x").toJson)
            _       <- ZIO.foreachDiscard(List(ana -> "ana", bill -> "bill", cy -> "cy", Some("gone@example.com") -> "gone"))((who, e) =>
                         call(r, Method.PUT, "/api/push", who, PushEndpoint(apple + e).toJson))
            on      <- call(r, Method.GET, "/api/push", bill)
            _       <- call(r, Method.DELETE, "/api/push", cy)
            cyOff   <- call(r, Method.GET, "/api/push", cy)
            start    = (id: String, who: Option[String]) => call(r, Method.POST, s"/api/lists/$G/trip", who, StartTrip(id, "Clark's Market").toJson)
            first   <- start("trip-1", ana)
            got     <- sent.take.timeout(5.seconds)
            _       <- start("trip-1", ana)             // the Outbox replaying it
            _       <- start("trip-2", bill)            // someone else, while trip-1 is still open
            _       <- call(r, Method.POST, s"/api/lists/$G/done", ana)
            _       <- start("trip-1", ana)             // replayed after it's done
            _       <- ZIO.sleep(300.millis)
            more    <- sent.takeAll
            _       <- start("trip-3", bill)            // a new trip: Ana hears about it
            next    <- sent.take.timeout(5.seconds)
          yield assertTrue(
            off._2.fromJson[HeadsUpSetting] == Right(HeadsUpSetting(available = true, on = false)),
            key._2 == "\"test-key\"",
            bad._1 == Status.BadRequest,
            on._2.fromJson[HeadsUpSetting] == Right(HeadsUpSetting(available = true, on = true)),
            cyOff._2.fromJson[HeadsUpSetting] == Right(HeadsUpSetting(available = true, on = false)),
            first._1 == Status.Ok,
            got.contains(apple + "bill"), more.isEmpty, next.contains(apple + "ana"),
          )
        })
      } @@ withDb @@ TestAspect.withLiveClock,
      test("without push keys the setting says it isn't available, and starting a trip still works") {
        ZIO.scoped(app.flatMap { r =>
          for
            setting <- call(r, Method.GET, "/api/push", ana)
            on      <- call(r, Method.PUT, "/api/push", ana, PushEndpoint("https://web.push.apple.com/x").toJson)
            trip    <- call(r, Method.POST, s"/api/lists/$G/trip", ana, StartTrip("t", "Clark's Market").toJson)
          yield assertTrue(
            setting._2.fromJson[HeadsUpSetting] == Right(HeadsUpSetting(available = false, on = false)),
            on._1 == Status.ServiceUnavailable, trip._1 == Status.Ok,
          )
        })
      } @@ withDb,
    ),
    suite("each list's own look")(
      test("\"Name: gift\" is read on gift lists only, and a person carries on to the next pieces") {
        assertTrue(
          forWhom("ana: scarf") == Some(("Ana", "scarf")),
          forWhom("scarf") == None, forWhom(": scarf") == None, forWhom("Ana:") == None,
          forWhom("https://example.com") == None,
          ListStore.read(Kind.Gifts, "Ana: scarf") == ("Ana", Entry("scarf", "scarf", None, None)),
          ListStore.read(Kind.Gifts, "lego", lastFor = "Ana")._1 == "Ana",
          ListStore.read(Kind.Todo, "Call the vet at 3")._2.name == "Call the vet at 3",
          ListStore.read(Kind.Packing, "3 shirts")._2 == Entry("3 shirts", "3 shirt", None, None),
          ListStore.read(Kind.Shopping, "2 cups flour")._2.amount.contains(2.0),
        )
      },
      test("a gift list groups by person, people by name and Anyone last; the same gift for two people stays two rows") {
        ZIO.scoped(app.flatMap { r =>
          for
            made  <- call(r, Method.POST, "/api/lists", ana, NewList("xmas", "Christmas", Kind.Gifts).toJson)
            _     <- call(r, Method.POST, "/api/lists/xmas/items", ana,
                       AddItems(List(Piece("g1", "Ben: lego"), Piece("g2", "ana: scarf"), Piece("g3", "socks"), Piece("g4", "Ben: socks"), Piece("g5", "books"))).toJson)
            _     <- call(r, Method.POST, "/api/lists/xmas/items", bill, AddItems(List(Piece("g6", "candles"))).toJson)
            got   <- call(r, Method.GET, "/api/lists/xmas", ana)
            lists <- call(r, Method.GET, "/api/lists", ana)
            v      = view(got._2)
            all    = lists._2.fromJson[List[ListSummary]].toOption.get
          yield assertTrue(
            made._1 == Status.Ok, view(made._2).list.kind == Kind.Gifts,
            v.sections.map(s => s.name -> s.rows.map(_.name)) == List(
              "Ana" -> List("scarf", "socks"), "Ben" -> List("lego", "socks", "books"), "Anyone" -> List("candles"),
            ),
            v.trip.isEmpty, v.store.isEmpty, v.list.open == 6,
            all.map(_.id) == List(G, "xmas"),
            all.find(_.id == "xmas").map(_.preview).contains("lego, scarf, socks, socks"),
          )
        })
      } @@ withDb,
      test("a to-do list keeps the order things were added, done ones after in the order they were done") {
        ZIO.scoped(app.flatMap { r =>
          for
            _ <- call(r, Method.POST, "/api/lists", ana, NewList("todo", "Weekend", Kind.Todo).toJson)
            // In one add, with ids out of order: the order typed is kept.
            _ <- call(r, Method.POST, "/api/lists/todo/items", ana,
                   AddItems(List(Piece("t9", "Rake leaves"), Piece("t2", "2 loads laundry"), Piece("t3", "Call the vet"), Piece("t1", "Bake cookies"))).toJson)
            _ <- call(r, Method.POST, "/api/items/t3/check", ana)
            _ <- call(r, Method.POST, "/api/items/t9/check", ana)
            v <- call(r, Method.GET, "/api/lists/todo", ana).map(b => view(b._2))
          yield assertTrue(
            v.sections.map(_.name) == List(""),
            rows(v).map(r => r.name -> r.checked) == List(
              "2 loads laundry" -> false, "Bake cookies" -> false, "Call the vet" -> true, "Rake leaves" -> true,
            ),
            rows(v).forall(_.amountText.isEmpty), v.checked == 2,
          )
        })
      } @@ withDb @@ TestAspect.withLiveClock,
      test("a packing list is one group by name; Uncheck all unticks everything and Undo ticks the same rows again") {
        ZIO.scoped(app.flatMap { r =>
          for
            _      <- call(r, Method.POST, "/api/lists", ana, NewList("camp", "Camping", Kind.Packing).toJson)
            _      <- call(r, Method.POST, "/api/lists/camp/items", ana,
                        AddItems(List(Piece("p1", "tent"), Piece("p2", "Sleeping bags"), Piece("p3", "headlamp"), Piece("p4", "stove"))).toJson)
            _      <- ZIO.foreachDiscard(List("p1", "p3", "p4"))(id => call(r, Method.POST, s"/api/items/$id/check", ana))
            un     <- call(r, Method.POST, "/api/lists/camp/uncheck-all", ana)
            result  = un._2.fromJson[Unchecked].toOption.get
            _      <- call(r, Method.POST, "/api/items/p2/check", bill) // ticked after: Undo leaves it be
            back   <- call(r, Method.POST, "/api/lists/camp/check-all", ana, ItemIds(result.ids).toJson).map(b => view(b._2))
            again  <- call(r, Method.POST, "/api/lists/camp/check-all", ana, ItemIds(result.ids).toJson).map(b => view(b._2))
            groc   <- call(r, Method.POST, s"/api/lists/$G/uncheck-all", ana)
          yield assertTrue(
            rows(result.view).map(_.name) == List("headlamp", "Sleeping bags", "stove", "tent"),
            result.ids == List("p1", "p3", "p4"), result.view.checked == 0,
            back.checked == 4, again == back,
            back.sections.map(_.name) == List(""), back.trip.isEmpty,
            groc._1 == Status.Ok,
          )
        })
      } @@ withDb,
      test("lists made before kinds are shopping lists; a list's kind can change, but not to or from Groceries") {
        ZIO.scoped(app.flatMap { r =>
          for
            made     <- call(r, Method.POST, "/api/lists", ana, """{"id":"costco","name":"Costco"}""")
            _        <- call(r, Method.POST, "/api/lists/costco/items", ana, AddItems(List(Piece("c1", "2 lb butter"))).toJson)
            toTodo   <- call(r, Method.PUT, "/api/lists/costco/kind", ana, SetKind(Kind.Todo).toJson)
            toGroc   <- call(r, Method.PUT, "/api/lists/costco/kind", ana, SetKind(Kind.Groceries).toJson)
            grocKind <- call(r, Method.PUT, s"/api/lists/$G/kind", ana, SetKind(Kind.Todo).toJson)
            badMake  <- call(r, Method.POST, "/api/lists", ana, NewList("x", "X", "groceries").toJson)
            back     <- call(r, Method.PUT, "/api/lists/costco/kind", ana, SetKind(Kind.Shopping).toJson)
          yield assertTrue(
            view(made._2).list.kind == Kind.Shopping,
            view(toTodo._2).sections.map(_.name) == List(""),
            toGroc._1 == Status.BadRequest, grocKind._1 == Status.BadRequest, badMake._1 == Status.BadRequest,
            view(back._2).sections.map(_.name) == List("Dairy & Eggs"),
          )
        })
      } @@ withDb,
      test("each person's mode is remembered on the server: grocery mode until they switch") {
        ZIO.scoped(app.flatMap { r =>
          for
            first <- call(r, Method.GET, "/api/me", ana)
            _     <- call(r, Method.PUT, "/api/me", ana, Prefs(allLists = true).toJson)
            mine  <- call(r, Method.GET, "/api/me", ana)
            his   <- call(r, Method.GET, "/api/me", bill)
          yield assertTrue(
            first._2.fromJson[Prefs] == Right(Prefs()),
            mine._2.fromJson[Prefs] == Right(Prefs(allLists = true)),
            his._2.fromJson[Prefs] == Right(Prefs(allLists = false)),
          )
        })
      } @@ withDb,
    ),
    suite("store awareness")(
      // Clark's Market's door, and points so far off it (1e-5 degrees of latitude is ~1.11 m).
      test("distance is great-circle metres") {
        val oneDegree = Places.metres(40.0, -105.0, 41.0, -105.0)
        val across    = Places.metres(39.7392, -104.9903, 39.7392 + 0.0027, -104.9903) // ~300 m north
        assertTrue(math.abs(oneDegree - 111195) < 50, math.abs(across - 300) < 2, Places.metres(1, 2, 1, 2) == 0.0)
      },
      test("the nearest store within reach wins; reach grows with accuracy, up to a point") {
        val clarks = Places.Spot("Clark's Market", 39.7392, -104.9903, 10)
        val costco = Places.Spot("Costco", 39.7392 + 0.0018, -104.9903, 10) // ~200 m north
        val spots  = List(clarks, costco)
        def at(dLat: Double, accuracy: Double) = Places.nearest(spots, 39.7392 + dLat, -104.9903, accuracy).map(_._1.store)
        assertTrue(
          at(0.0002, 15).contains("Clark's Market"),  // ~22 m from Clark's
          at(0.0016, 15).contains("Costco"),          // closer to Costco
          at(-0.0030, 20).isEmpty,                    // ~334 m south of Clark's: outside 300 + 20 + 10
          at(-0.0030, 100).contains("Clark's Market"), // a rougher fix reaches it
          at(-0.0060, 900).isEmpty,                   // ~667 m: slack stops at 200 m each
          at(0, 2000).isEmpty,                        // a cell-tower guess says nothing
          Places.nearest(Nil, 39.7, -104.9, 5).isEmpty,
          Places.nearest(spots, 91, 0, 5).isEmpty, !Places.valid(0, 0, -1), !Places.valid(Double.NaN, 0, 1),
        )
      },
      test("I'm at this store saves the store's spot (V7); nearest finds it, or nothing elsewhere") {
        ZIO.scoped(app.flatMap { r =>
          val door = StorePlace("Clark's Market", 39.7392, -104.9903, 12)
          for
            before <- call(r, Method.POST, "/api/stores/nearest", ana, Here(39.7392, -104.9903, 10).toJson)
            saved  <- call(r, Method.PUT, "/api/stores/place", ana, door.toJson)
            _      <- call(r, Method.PUT, "/api/stores/place", bill, StorePlace("costco", 39.80, -105.10, 30).toJson)
            rough  <- call(r, Method.PUT, "/api/stores/place", ana, StorePlace("Safeway", 39.7, -104.9, 900).toJson)
            bad    <- call(r, Method.POST, "/api/stores/nearest", ana, Here(120, 0, 10).toJson)
            near   <- call(r, Method.POST, "/api/stores/nearest", ana, Here(39.7394, -104.9901, 25).toJson)
            far    <- call(r, Method.POST, "/api/stores/nearest", ana, Here(39.76, -104.95, 25).toJson)
            stores <- call(r, Method.GET, "/api/stores", ana)
            _      <- call(r, Method.DELETE, "/api/stores/place?name=clark%27s%20market", ana)
            after  <- call(r, Method.POST, "/api/stores/nearest", ana, Here(39.7394, -104.9901, 25).toJson)
            signed <- call(r, Method.POST, "/api/stores/nearest", None, Here(39.7394, -104.9901, 25).toJson)
          yield
            val n = near._2.fromJson[NearestStore].toOption.get
            assertTrue(
              before._2.fromJson[NearestStore] == Right(NearestStore(None)),
              saved._2.fromJson[List[String]] == Right(List("Clark's Market")),
              rough._1 == Status.BadRequest, bad._1 == Status.BadRequest,
              n.store.contains("Clark's Market"), n.metres.exists(m => m > 20 && m < 35),
              far._2.fromJson[NearestStore] == Right(NearestStore(None)),
              stores._2.fromJson[List[String]] == Right(List("Clark's Market", "costco")),
              after._2.fromJson[NearestStore] == Right(NearestStore(None)),
              signed._1 == Status.Unauthorized,
            )
        })
      } @@ withDb,
      test("?shopping=<store> names a store; 1 and blanks don't") {
        assertTrue(
          Api.shoppingAt(Some("Clark's%20Market".replace("%20", " "))).contains("Clark's Market"),
          Api.shoppingAt(Some("  Costco ")).contains("Costco"),
          Api.shoppingAt(Some("1")).isEmpty, Api.shoppingAt(Some(" ")).isEmpty, Api.shoppingAt(None).isEmpty,
        )
      },
    ),
  )
