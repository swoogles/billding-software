package com.billding.feasts

import com.billding.cookbook.Ingredient
import com.billding.platform.testkit.Calls.call
import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.http.*
import zio.json.*
import zio.test.*

/** Recipes saved, read back, changed and deleted through the API, over a real database: the JSONB
  * ingredients and steps, the tags array and the empty columns all survive the trip.
  */
object RecipeApiSpec extends ZIOSpecDefault:
  private val ana = Some("ana@example.com")

  private def as[A: JsonDecoder](body: String): A = body.fromJson[A].fold(e => throw RuntimeException(s"$e: $body"), identity)

  private val soup = RecipeDraft(
    "  Soup ",
    servings = Some(0),
    ingredients = List(Ingredient("i1", "salt", onList = false), Ingredient("i2", "leek", Some(2)), Ingredient("i3", "  ")),
    steps = List(Step("s1", "Chop the leek.", List("i2"))),
    tags = List(" Dinner", "dinner", "Soup"),
  )

  def spec = suite("Recipe API")(
    test("create, find, update, list and delete keep every column") {
      ZIO.scoped(TestDatabase.pool("feasts").flatMap { ds =>
        val routes = Api(RecipeStore(ds)).routes
        for
          created  <- call(routes, Method.POST, "/api/recipes", ana, soup.toJson)
          saved     = as[Recipe](created._2)
          got      <- call(routes, Method.GET, s"/api/recipes/${saved.id}", ana)
          changed  <- call(routes, Method.PUT, s"/api/recipes/${saved.id}", ana,
                        soup.copy(title = "Leek soup", servings = Some(4), notes = Some("Freezes well."), tags = Nil).toJson)
          all      <- call(routes, Method.GET, "/api/recipes", ana)
          untitled <- call(routes, Method.POST, "/api/recipes", ana, soup.copy(title = " ").toJson)
          garbage  <- call(routes, Method.POST, "/api/recipes", ana, "{")
          missing  <- call(routes, Method.PUT, "/api/recipes/nope", ana, soup.toJson)
          _        <- call(routes, Method.DELETE, s"/api/recipes/${saved.id}", ana)
          gone     <- call(routes, Method.GET, s"/api/recipes/${saved.id}", ana)
        yield
          val updated = as[Recipe](changed._2)
          assertTrue(
            created._1 == Status.Created, saved.title == "Soup", saved.servings.isEmpty, saved.notes.isEmpty,
            // Tidied, and what has to be bought comes first.
            saved.ingredients.map(_.id) == List("i2", "i1"), saved.ingredients.head.amount.contains(2.0),
            saved.steps == soup.steps, saved.tags == List("dinner", "soup"), saved.createdBy == "ana@example.com",
            saved.createdAt.nonEmpty, as[Recipe](got._2) == saved,
            updated.title == "Leek soup", updated.servings.contains(4), updated.notes.contains("Freezes well."), updated.tags.isEmpty,
            updated.createdAt == saved.createdAt,
            as[List[Recipe]](all._2).map(_.id) == List(saved.id),
            untitled == (Status.BadRequest, """{"error":"A recipe needs a title."}"""),
            garbage._1 == Status.BadRequest, missing._1 == Status.NotFound, gone._1 == Status.NotFound,
          )
      })
    },
  ) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore) @@ TestAspect.withLiveClock
