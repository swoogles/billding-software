package com.billding.feasts

import com.augustnagro.magnum.*
import com.billding.cookbook.Ingredient
import com.billding.platform.db.{Pg, Sql}
import com.billding.platform.db.Pg.given
import zio.*

import java.time.Instant
import javax.sql.DataSource

/** Recipes in the `feasts` schema. */
final class RecipeStore(ds: DataSource):
  import RecipeStore.{given, *}

  private val db = Sql(ds, "feasts")

  /** Newest first. */
  def all: Task[List[Recipe]] =
    db.connect("list")(sql"SELECT $Columns FROM recipes ORDER BY created_at DESC, id".query[Row].run().map(_.recipe).toList)

  def find(id: String): Task[Option[Recipe]] =
    db.connect("find")(sql"SELECT $Columns FROM recipes WHERE id = $id".query[Row].run().headOption.map(_.recipe))

  /** A new recipe, with an id like the original app's Firestore ones (20 letters and digits). */
  def create(d: RecipeDraft, by: String): Task[String] =
    val id = scala.util.Random.alphanumeric.take(20).mkString
    db.connect("create") {
      sql"""INSERT INTO recipes (id, title, servings, ingredients, steps, notes, source_url, tags, created_by, updated_by)
            VALUES ($id, ${d.title}, ${d.servings}, ${d.ingredients}, ${d.steps}, ${d.notes}, ${d.sourceUrl}, ${d.tags}, $by, $by)"""
        .update.run()
      id
    }

  /** False when there's no such recipe. */
  def update(id: String, d: RecipeDraft, by: String): Task[Boolean] =
    db.connect("update") {
      sql"""UPDATE recipes SET title = ${d.title}, servings = ${d.servings}, ingredients = ${d.ingredients}, steps = ${d.steps},
              notes = ${d.notes}, source_url = ${d.sourceUrl}, tags = ${d.tags}, updated_by = $by, updated_at = now()
            WHERE id = $id""".update.run() == 1
    }

  def delete(id: String): Task[Unit] =
    db.connect("delete")(sql"DELETE FROM recipes WHERE id = $id".update.run()).unit

object RecipeStore:
  private given ingredients: DbCodec[List[Ingredient]] = Pg.jsonb
  private given steps: DbCodec[List[Step]]             = Pg.jsonb

  private val Columns = SqlLiteral(
    "id, title, servings, ingredients, steps, notes, source_url, tags, created_by, updated_by, created_at, updated_at"
  )

  /** A `recipes` row, in [[Columns]] order. */
  private final case class Row(
    id: String, title: String, servings: Option[Int], ingredients: List[Ingredient], steps: List[Step],
    notes: Option[String], sourceUrl: Option[String], tags: List[String], createdBy: String, updatedBy: String,
    createdAt: Instant, updatedAt: Instant,
  ) derives DbCodec:
    def recipe: Recipe =
      Recipe(id, title, servings, ingredients, steps, notes, sourceUrl, tags, createdBy, updatedBy,
        createdAt.toString, updatedAt.toString).groceriesFirst
