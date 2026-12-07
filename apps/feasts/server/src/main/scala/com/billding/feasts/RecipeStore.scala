package com.billding.feasts

import zio.*
import zio.json.*

import java.sql.{Connection, ResultSet}
import javax.sql.DataSource

/** Recipes in the `feasts` schema. */
final class RecipeStore(ds: DataSource):
  private def withConnection[A](stage: String)(f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val c = ds.getConnection
      try f(c) finally c.close()
    }.tapErrorCause(cause => ZIO.logErrorCause("Recipe query failed", cause) @@ ZIOAspect.annotated("stage", s"feasts-$stage"))

  private val Columns =
    "id, title, servings, ingredients::text, steps::text, notes, source_url, tags, created_by, updated_by, created_at, updated_at"

  private def read(rs: ResultSet): Recipe =
    def json[A: JsonDecoder](col: Int) = rs.getString(col).fromJson[A].fold(e => throw IllegalStateException(s"bad JSON in column $col: $e"), identity)
    Recipe(
      id = rs.getString(1),
      title = rs.getString(2),
      servings = Option(rs.getObject(3)).map(_.asInstanceOf[Number].intValue),
      ingredients = json[List[Ingredient]](4),
      steps = json[List[Step]](5),
      notes = Option(rs.getString(6)),
      sourceUrl = Option(rs.getString(7)),
      tags = rs.getArray(8).getArray.asInstanceOf[Array[AnyRef]].map(_.toString).toList,
      createdBy = rs.getString(9),
      updatedBy = rs.getString(10),
      createdAt = rs.getTimestamp(11).toInstant.toString,
      updatedAt = rs.getTimestamp(12).toInstant.toString,
    ).groceriesFirst

  /** Newest first. */
  def all: Task[List[Recipe]] =
    withConnection("list") { c =>
      val rs = c.createStatement().executeQuery(s"SELECT $Columns FROM recipes ORDER BY created_at DESC, id")
      val b  = List.newBuilder[Recipe]
      while rs.next() do b += read(rs)
      b.result()
    }

  /** A new recipe, with an id like the original app's Firestore ones (20 letters and digits). */
  def create(draft: RecipeDraft, by: String): Task[String] =
    val id = scala.util.Random.alphanumeric.take(20).mkString
    withConnection("create") { c =>
      val s = c.prepareStatement(
        """INSERT INTO recipes (id, title, servings, ingredients, steps, notes, source_url, tags, created_by, updated_by)
          |VALUES (?, ?, ?, ?::jsonb, ?::jsonb, ?, ?, ?, ?, ?)""".stripMargin
      )
      fill(c, s, draft, 2)
      s.setString(1, id); s.setString(9, by); s.setString(10, by)
      s.executeUpdate()
      id
    }

  /** False when there's no such recipe. */
  def update(id: String, draft: RecipeDraft, by: String): Task[Boolean] =
    withConnection("update") { c =>
      val s = c.prepareStatement(
        """UPDATE recipes SET title = ?, servings = ?, ingredients = ?::jsonb, steps = ?::jsonb, notes = ?, source_url = ?, tags = ?,
          |  updated_by = ?, updated_at = now() WHERE id = ?""".stripMargin
      )
      fill(c, s, draft, 1)
      s.setString(8, by); s.setString(9, id)
      s.executeUpdate() == 1
    }

  def delete(id: String): Task[Unit] =
    withConnection("delete") { c =>
      val s = c.prepareStatement("DELETE FROM recipes WHERE id = ?")
      s.setString(1, id)
      s.executeUpdate()
      ()
    }

  /** Sets a draft's seven columns, starting at parameter `from`. */
  private def fill(c: Connection, s: java.sql.PreparedStatement, d: RecipeDraft, from: Int): Unit =
    s.setString(from, d.title)
    d.servings.fold(s.setNull(from + 1, java.sql.Types.INTEGER))(n => s.setInt(from + 1, n))
    s.setString(from + 2, d.ingredients.toJson)
    s.setString(from + 3, d.steps.toJson)
    s.setString(from + 4, d.notes.orNull)
    s.setString(from + 5, d.sourceUrl.orNull)
    s.setArray(from + 6, c.createArrayOf("text", d.tags.toArray[AnyRef]))

  def find(id: String): Task[Option[Recipe]] =
    withConnection("find") { c =>
      val s = c.prepareStatement(s"SELECT $Columns FROM recipes WHERE id = ?")
      s.setString(1, id)
      val rs = s.executeQuery()
      Option.when(rs.next())(read(rs))
    }
