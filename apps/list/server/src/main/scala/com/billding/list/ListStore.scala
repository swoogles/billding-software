package com.billding.list

import com.billding.list.Api.*
import com.billding.platform.db.Sql
import zio.*

import java.sql.{Connection, PreparedStatement, ResultSet, Timestamp}
import javax.sql.DataSource

/** Why a change wasn't made, in words for the person. */
enum Problem(val message: String):
  case NotFound(what: String) extends Problem(s"No such $what.")
  case NotAllowed(why: String) extends Problem(why)

/** The lists in the `list` schema. Everything a person can undo is kept (deleted_at, bought_trip),
  * so undo is setting a column back, and a replayed write with the same id finds its row.
  */
final class ListStore(ds: DataSource):
  private val db = Sql(ds, "list")

  /** The Groceries row comes with the schema; this puts it back if it ever went missing. */
  def ensureGroceries: Task[Unit] =
    db("groceries") { c =>
      c.createStatement().executeUpdate(
        s"INSERT INTO lists (id, name, kind) VALUES ('$GroceriesId', 'Groceries', 'groceries') ON CONFLICT (id) DO NOTHING"
      )
      ()
    }

  // ---- lists ------------------------------------------------------------------------------

  /** Groceries first, then the others by name; archived ones last. */
  def lists: Task[List[ListSummary]] =
    db("lists") { c =>
      val rs = c.createStatement().executeQuery(
        """SELECT l.id, l.name, l.kind, l.archived,
          |  (SELECT count(*) FROM items i WHERE i.list_id = l.id AND i.deleted_at IS NULL AND i.bought_trip IS NULL AND NOT i.checked)
          |FROM lists l ORDER BY l.archived, l.kind = 'custom', lower(l.name)""".stripMargin
      )
      rows(rs)(summary)
    }

  private def summary(rs: ResultSet): ListSummary =
    ListSummary(rs.getString(1), rs.getString(2), rs.getString(3) == "groceries", rs.getBoolean(4), rs.getInt(5))

  private def findList(c: Connection, id: String): Option[ListSummary] =
    val s = c.prepareStatement(
      """SELECT l.id, l.name, l.kind, l.archived,
        |  (SELECT count(*) FROM items i WHERE i.list_id = l.id AND i.deleted_at IS NULL AND i.bought_trip IS NULL AND NOT i.checked)
        |FROM lists l WHERE l.id = ?""".stripMargin
    )
    s.setString(1, id)
    val rs = s.executeQuery()
    Option.when(rs.next())(summary(rs))

  /** A new list with the phone's id; sending it again changes nothing. */
  def createList(id: String, name: String): Task[Unit] =
    db("create-list") { c =>
      val s = c.prepareStatement("INSERT INTO lists (id, name) VALUES (?, ?) ON CONFLICT (id) DO NOTHING")
      s.setString(1, id); s.setString(2, name)
      s.executeUpdate()
      ()
    }

  private def custom(c: Connection, id: String): Either[Problem, ListSummary] =
    findList(c, id) match
      case None                    => Left(Problem.NotFound("list"))
      case Some(l) if l.groceries  => Left(Problem.NotAllowed("Groceries is always here, just as it is."))
      case Some(l)                 => Right(l)

  def rename(id: String, name: String): Task[Either[Problem, Unit]] =
    db("rename-list") { c =>
      custom(c, id).map { _ =>
        val s = c.prepareStatement("UPDATE lists SET name = ? WHERE id = ?")
        s.setString(1, name); s.setString(2, id)
        s.executeUpdate()
        ()
      }
    }

  /** Archiving is how a list goes away (and Undo brings it back); Groceries never does. */
  def setArchived(id: String, archived: Boolean): Task[Either[Problem, Unit]] =
    db("archive-list") { c =>
      custom(c, id).map { _ =>
        val s = c.prepareStatement("UPDATE lists SET archived = ? WHERE id = ?")
        s.setBoolean(1, archived); s.setString(2, id)
        s.executeUpdate()
        ()
      }
    }

  // ---- the list view ----------------------------------------------------------------------

  private final case class ItemRow(id: String, name: String, section: String, note: String, addedBy: String, checked: Boolean, created: Timestamp)
  private final case class PartRow(itemId: String, source: String, addedBy: Option[String], recipeId: Option[String], recipeTitle: Option[String], amount: Option[Double], unit: Option[String])

  /** The list ready to draw for `me`: sections in the fixed order, rows by name within each. */
  def view(listId: String, me: String): Task[Option[ListView]] =
    db("view")(c => findList(c, listId).map(viewOf(c, _, me)))

  private def viewOf(c: Connection, list: ListSummary, me: String): ListView =
    val s = c.prepareStatement(
      """SELECT id, name, section, note, added_by, checked, created_at FROM items
        |WHERE list_id = ? AND deleted_at IS NULL AND bought_trip IS NULL""".stripMargin
    )
    s.setString(1, list.id)
    val items = rows(s.executeQuery())(rs =>
      ItemRow(rs.getString(1), rs.getString(2), rs.getString(3), rs.getString(4), rs.getString(5), rs.getBoolean(6), rs.getTimestamp(7))
    )
    val p = c.prepareStatement(
      """SELECT p.item_id, p.source, p.added_by, p.recipe_id, p.recipe_title, p.amount, p.unit FROM parts p JOIN items i ON i.id = p.item_id
        |WHERE i.list_id = ? AND i.deleted_at IS NULL AND i.bought_trip IS NULL ORDER BY p.added_at, p.id""".stripMargin
    )
    p.setString(1, list.id)
    val parts = rows(p.executeQuery())(rs =>
      PartRow(rs.getString(1), rs.getString(2), Option(rs.getString(3)), Option(rs.getString(4)), Option(rs.getString(5)), Option(rs.getObject(6)).map(_.asInstanceOf[Number].doubleValue), Option(rs.getString(7)))
    ).groupBy(_.itemId)
    val byName  = Ordering.by[ItemRow, (String, Long)](i => (i.name.toLowerCase, i.created.getTime))
    val drawn   = items.sorted(using byName).map(i => row(i, parts.getOrElse(i.id, Nil), me))
    val sections = Api.Sections.flatMap(name => Some(SectionView(name, drawn.filter(_.section == name))).filter(_.rows.nonEmpty))
    // A section no longer in the fixed list (shouldn't happen) still shows, under Other's place.
    val stray = drawn.filterNot(r => Api.Sections.contains(r.section))
    ListView(
      list = list.copy(open = items.count(!_.checked)),
      sections = if stray.isEmpty then sections else sections :+ SectionView(SectionGuess.Other, stray),
      trip = openTrip(c, list.id),
      checked = items.count(_.checked),
    )

  private def row(i: ItemRow, parts: List[PartRow], me: String): Row =
    val amount  = Quantities.total(parts.map(p => Quantities.Part(p.amount, p.unit)))
    val sources = parts.flatMap(_.recipeTitle).distinct
    val recipes = parts.flatMap(p => p.recipeId.zip(p.recipeTitle)).distinctBy(_._1).map(RecipeRef(_, _))
    val adders  = (i.addedBy :: parts.filter(_.source == "manual").flatMap(_.addedBy)).distinct
    val others  = adders.filterNot(_.equalsIgnoreCase(me)).map(People.firstName)
    val detail  = (amount :: sources ++ others).filter(_.nonEmpty).mkString(" · ")
    Row(i.id, i.name, amount, detail, sources, People.firstName(i.addedBy), i.note, i.section, i.checked, recipes)

  private def openTrip(c: Connection, listId: String): Option[Trip] =
    val s = c.prepareStatement("SELECT id, store, started_by, started_at FROM trips WHERE list_id = ? AND done_at IS NULL")
    s.setString(1, listId)
    val rs = s.executeQuery()
    Option.when(rs.next())(Trip(rs.getString(1), Option(rs.getString(2)), People.firstName(rs.getString(3)), rs.getTimestamp(4).toInstant.toString))

  // ---- items ------------------------------------------------------------------------------

  /** Each piece parsed and merged into an unchecked item with the same name on this list, or a
    * new line (with the piece's id). A piece already saved (same id) is skipped.
    */
  def add(listId: String, pieces: List[Piece], by: String): Task[Either[Problem, Unit]] =
    db.tx("add") { c =>
      lock(c, listId)
      findList(c, listId) match
        case None => Left(Problem.NotFound("list"))
        case Some(_) =>
          pieces.foreach { piece =>
            if !exists(c, "parts", piece.id) && !exists(c, "items", piece.id) then
              val e = Entry.parse(piece.text)
              if e.key.nonEmpty then
                val itemId = openItem(c, listId, e.key).getOrElse {
                  val s = c.prepareStatement("INSERT INTO items (id, list_id, name, key, section, added_by) VALUES (?, ?, ?, ?, ?, ?)")
                  s.setString(1, piece.id); s.setString(2, listId); s.setString(3, e.name); s.setString(4, e.key)
                  s.setString(5, sectionFor(c, e.key)); s.setString(6, by)
                  s.executeUpdate()
                  piece.id
                }
                insertPart(c, piece.id, itemId, "manual", Some(by), None, None, e)
          }
          Right(())
    }

  /** Adds to one list take turns, so two quick adds of "flour" still make one row. */
  private def lock(c: Connection, listId: String): Unit =
    val s = c.prepareStatement("SELECT 1 FROM lists WHERE id = ? FOR UPDATE")
    s.setString(1, listId)
    s.executeQuery()
    ()

  private def exists(c: Connection, table: String, id: String): Boolean =
    val s = c.prepareStatement(s"SELECT 1 FROM $table WHERE id = ?")
    s.setString(1, id)
    s.executeQuery().next()

  /** The unchecked item with this key on the list, if any (a checked one starts a new line). */
  private def openItem(c: Connection, listId: String, key: String): Option[String] =
    val s = c.prepareStatement(
      """SELECT id FROM items WHERE list_id = ? AND key = ? AND NOT checked AND deleted_at IS NULL AND bought_trip IS NULL
        |ORDER BY created_at LIMIT 1""".stripMargin
    )
    s.setString(1, listId); s.setString(2, key)
    val rs = s.executeQuery()
    Option.when(rs.next())(rs.getString(1))

  private def sectionFor(c: Connection, key: String): String =
    val s = c.prepareStatement("SELECT section FROM section_overrides WHERE key = ?")
    s.setString(1, key)
    val rs = s.executeQuery()
    if rs.next() then rs.getString(1) else SectionGuess.guess(key)

  private def insertPart(c: Connection, id: String, itemId: String, source: String, by: Option[String], recipeId: Option[String], recipeTitle: Option[String], e: Entry): Unit =
    val s = c.prepareStatement(
      "INSERT INTO parts (id, item_id, source, added_by, recipe_id, recipe_title, amount, unit) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
    )
    s.setString(1, id); s.setString(2, itemId); s.setString(3, source); s.setString(4, by.orNull)
    s.setString(5, recipeId.orNull); s.setString(6, recipeTitle.orNull)
    e.amount.fold(s.setNull(7, java.sql.Types.DOUBLE))(s.setDouble(7, _))
    s.setString(8, e.unit.orNull)
    s.executeUpdate()
    ()

  /** The list an item is on (deleted or bought ones too, for undo). */
  def listOf(itemId: String): Task[Option[String]] =
    db("item-list") { c =>
      val s = c.prepareStatement("SELECT list_id FROM items WHERE id = ?")
      s.setString(1, itemId)
      val rs = s.executeQuery()
      Option.when(rs.next())(rs.getString(1))
    }

  /** Name, note and section; a new section is remembered for the item's name. */
  def edit(itemId: String, change: ItemEdit): Task[Either[Problem, Unit]] =
    db.tx("edit") { c =>
      val s = c.prepareStatement("SELECT key FROM items WHERE id = ? AND deleted_at IS NULL")
      s.setString(1, itemId)
      val rs = s.executeQuery()
      if !rs.next() then Left(Problem.NotFound("item"))
      else
        val oldKey = rs.getString(1)
        change.name.foreach { n =>
          val u = c.prepareStatement("UPDATE items SET name = ?, key = ? WHERE id = ?")
          u.setString(1, n); u.setString(2, Entry.key(n)); u.setString(3, itemId)
          u.executeUpdate()
        }
        change.note.foreach { n =>
          val u = c.prepareStatement("UPDATE items SET note = ? WHERE id = ?")
          u.setString(1, n); u.setString(2, itemId)
          u.executeUpdate()
        }
        change.section.foreach { sec =>
          val u = c.prepareStatement("UPDATE items SET section = ? WHERE id = ?")
          u.setString(1, sec); u.setString(2, itemId)
          u.executeUpdate()
          val key = change.name.map(Entry.key).getOrElse(oldKey)
          val o = c.prepareStatement(
            """INSERT INTO section_overrides (key, section) VALUES (?, ?)
              |ON CONFLICT (key) DO UPDATE SET section = excluded.section, updated_at = now()""".stripMargin
          )
          o.setString(1, key); o.setString(2, sec)
          o.executeUpdate()
        }
        Right(())
    }

  /** Ticks or unticks an item; doing it twice is the same as once. */
  def setChecked(itemId: String, checked: Boolean, by: String): Task[Either[Problem, Unit]] =
    db("check") { c =>
      val s = c.prepareStatement(
        """UPDATE items SET checked = ?, checked_by = CASE WHEN ? THEN ? END, checked_at = CASE WHEN ? THEN now() END
          |WHERE id = ? AND deleted_at IS NULL AND bought_trip IS NULL AND checked <> ?""".stripMargin
      )
      s.setBoolean(1, checked); s.setBoolean(2, checked); s.setString(3, by); s.setBoolean(4, checked)
      s.setString(5, itemId); s.setBoolean(6, checked)
      if s.executeUpdate() == 1 || live(c, itemId) then Right(()) else Left(Problem.NotFound("item"))
    }

  private def live(c: Connection, itemId: String): Boolean =
    val s = c.prepareStatement("SELECT 1 FROM items WHERE id = ? AND deleted_at IS NULL AND bought_trip IS NULL")
    s.setString(1, itemId)
    s.executeQuery().next()

  /** Removes an item, or (deleted = false) puts it back. */
  def setDeleted(itemId: String, deleted: Boolean): Task[Either[Problem, Unit]] =
    db("delete") { c =>
      val s = c.prepareStatement(
        s"UPDATE items SET deleted_at = ${if deleted then "COALESCE(deleted_at, now())" else "NULL"} WHERE id = ?"
      )
      s.setString(1, itemId)
      if s.executeUpdate() == 1 then Right(()) else Left(Problem.NotFound("item"))
    }

  // ---- trips ------------------------------------------------------------------------------

  /** Starts shopping at `store` (the list's open trip moves there if there already is one). */
  def startTrip(listId: String, tripId: String, store: String, by: String): Task[Either[Problem, Unit]] =
    db.tx("start-trip") { c =>
      findList(c, listId) match
        case None => Left(Problem.NotFound("list"))
        case Some(_) =>
          openTrip(c, listId) match
            case Some(t) =>
              val u = c.prepareStatement("UPDATE trips SET store = ? WHERE id = ?")
              u.setString(1, store); u.setString(2, t.id)
              u.executeUpdate()
            case None =>
              val s = c.prepareStatement(
                "INSERT INTO trips (id, list_id, store, started_by) VALUES (?, ?, ?, ?) ON CONFLICT (id) DO NOTHING"
              )
              s.setString(1, tripId); s.setString(2, listId); s.setString(3, store); s.setString(4, by)
              s.executeUpdate()
          Right(())
    }

  /** Done shopping: every checked item goes into history with the trip's store and the time, in
    * the order it was checked (check events, for learning store order). With no trip started,
    * one is made for the record, with `givenId` (made on the phone) when there is one. The trip's
    * id comes back for Undo; sending it again for a trip that's done changes nothing.
    */
  def done(listId: String, by: String, givenId: Option[String] = None): Task[Either[Problem, (String, Int)]] =
    db.tx("done") { c =>
      lazy val finished = givenId.exists { id =>
        val q = c.prepareStatement("SELECT 1 FROM trips WHERE id = ? AND list_id = ? AND done_at IS NOT NULL")
        q.setString(1, id); q.setString(2, listId)
        q.executeQuery().next()
      }
      findList(c, listId) match
        case None => Left(Problem.NotFound("list"))
        // Sent again (the phone's Outbox replaying it): that trip is already done.
        case Some(_) if openTrip(c, listId).isEmpty && finished => Right((givenId.get, 0))
        case Some(_) =>
          val (tripId, store) = openTrip(c, listId) match
            case Some(t) => (t.id, t.store)
            case None =>
              val id = givenId.getOrElse(java.util.UUID.randomUUID().toString)
              val s  = c.prepareStatement("INSERT INTO trips (id, list_id, store, started_by) VALUES (?, ?, NULL, ?)")
              s.setString(1, id); s.setString(2, listId); s.setString(3, by)
              s.executeUpdate()
              (id, None)
          val q = c.prepareStatement(
            """SELECT id, key, name, section FROM items WHERE list_id = ? AND checked AND deleted_at IS NULL AND bought_trip IS NULL
              |ORDER BY checked_at, id""".stripMargin
          )
          q.setString(1, listId)
          val bought = rows(q.executeQuery())(rs => (rs.getString(1), rs.getString(2), rs.getString(3), rs.getString(4)))
          val h = c.prepareStatement(
            "INSERT INTO history (trip_id, list_id, item_id, key, display_name, section, store) VALUES (?, ?, ?, ?, ?, ?, ?)"
          )
          val e = c.prepareStatement("INSERT INTO check_events (trip_id, seq, item_key, section) VALUES (?, ?, ?, ?)")
          val m = c.prepareStatement("UPDATE items SET bought_trip = ? WHERE id = ?")
          bought.zipWithIndex.foreach { case ((id, key, name, section), seq) =>
            h.setString(1, tripId); h.setString(2, listId); h.setString(3, id); h.setString(4, key)
            h.setString(5, name); h.setString(6, section); h.setString(7, store.orNull); h.executeUpdate()
            e.setString(1, tripId); e.setInt(2, seq); e.setString(3, key); e.setString(4, section); e.executeUpdate()
            m.setString(1, tripId); m.setString(2, id); m.executeUpdate()
          }
          val d = c.prepareStatement("UPDATE trips SET done_at = now() WHERE id = ?")
          d.setString(1, tripId); d.executeUpdate()
          Right((tripId, bought.size))
    }

  /** Undoes Done shopping: the items come back checked, their history and check events go, and the
    * trip is open again (unless another has started since). The list's id comes back.
    */
  def undoDone(tripId: String): Task[Either[Problem, String]] =
    db.tx("undo-done") { c =>
      val s = c.prepareStatement("SELECT list_id, store, done_at FROM trips WHERE id = ?")
      s.setString(1, tripId)
      val rs = s.executeQuery()
      if !rs.next() then Left(Problem.NotFound("trip"))
      else
        val listId = rs.getString(1)
        val store  = Option(rs.getString(2))
        val wasDone = rs.getTimestamp(3) != null
        if wasDone then
          for sql <- List(
              "UPDATE items SET bought_trip = NULL WHERE bought_trip = ?",
              "DELETE FROM history WHERE trip_id = ?",
              "DELETE FROM check_events WHERE trip_id = ?",
            )
          do
            val u = c.prepareStatement(sql)
            u.setString(1, tripId); u.executeUpdate()
          if store.isEmpty then
            val u = c.prepareStatement("DELETE FROM trips WHERE id = ?")
            u.setString(1, tripId); u.executeUpdate()
          else if openTrip(c, listId).isEmpty then
            val u = c.prepareStatement("UPDATE trips SET done_at = NULL WHERE id = ?")
            u.setString(1, tripId); u.executeUpdate()
        Right(listId)
    }

  // ---- stores and suggestions -------------------------------------------------------------

  def stores: Task[List[String]] =
    db("stores")(c => rows(c.createStatement().executeQuery("SELECT name FROM stores ORDER BY lower(name)"))(_.getString(1)))

  /** Adds a store (once, whatever its capitals); the stored spelling comes back. */
  def addStore(name: String, by: String): Task[String] =
    db("add-store") { c =>
      val s = c.prepareStatement("INSERT INTO stores (name, created_by) VALUES (?, ?) ON CONFLICT DO NOTHING")
      s.setString(1, name); s.setString(2, by)
      s.executeUpdate()
      val q = c.prepareStatement("SELECT name FROM stores WHERE lower(name) = lower(?)")
      q.setString(1, name)
      val rs = q.executeQuery()
      if rs.next() then rs.getString(1) else name
    }

  /** Names for the add bar's suggestions: what's been bought or added most often, then most
    * recently, one spelling per name (the latest).
    */
  def suggestions(limit: Int = 300): Task[List[String]] =
    db("suggestions") { c =>
      val s = c.prepareStatement(
        """WITH seen AS (
          |  SELECT key, display_name AS name, bought_at AS at FROM history
          |  UNION ALL SELECT key, name, created_at FROM items WHERE deleted_at IS NULL
          |)
          |SELECT (array_agg(name ORDER BY at DESC))[1], count(*) AS n, max(at) AS last FROM seen
          |GROUP BY key ORDER BY n DESC, last DESC LIMIT ?""".stripMargin
      )
      s.setInt(1, limit)
      rows(s.executeQuery())(_.getString(1))
    }

  // ---- Feasts: a recipe's groceries ----------------------------------------------------------

  /** A recipe's ingredients onto Groceries. Adding the same recipe again replaces its parts, so a
    * double tap is harmless, and a row the recipe already had keeps its id, section and note.
    * Checked items are never touched: a match only merges into an unchecked one.
    */
  def addRecipe(recipeId: String, title: String, entries: List[Entry], by: String): Task[Unit] =
    db.tx("add-recipe") { c =>
      lock(c, GroceriesId)
      val before = deleteRecipeParts(c, recipeId)
      entries.filter(_.key.nonEmpty).foreach { e =>
        val partId = java.util.UUID.randomUUID().toString
        val itemId = openItem(c, GroceriesId, e.key).getOrElse {
          val s = c.prepareStatement("INSERT INTO items (id, list_id, name, key, section, added_by) VALUES (?, ?, ?, ?, ?, ?)")
          s.setString(1, partId); s.setString(2, GroceriesId); s.setString(3, e.name); s.setString(4, e.key)
          s.setString(5, sectionFor(c, e.key)); s.setString(6, by)
          s.executeUpdate()
          partId
        }
        insertPart(c, partId, itemId, "recipe", Some(by), Some(recipeId), Some(title), e)
      }
      // Rows the recipe had before and no longer needs go, unless something else is on them.
      dropEmpty(c, before)
      ()
    }

  /** Takes one recipe's amounts off Groceries; an unchecked row left with nothing goes too. Kept
    * for Undo: the removal's id, or None when the recipe had nothing (still open) on the list.
    */
  def removeRecipe(recipeId: String, givenId: Option[String] = None): Task[Option[String]] =
    db.tx("remove-recipe") { c =>
      lock(c, GroceriesId)
      val removal = givenId.getOrElse(java.util.UUID.randomUUID().toString)
      val seen    = c.prepareStatement("SELECT 1 FROM removals WHERE id = ?")
      seen.setString(1, removal)
      // Sent again (the phone's Outbox replaying it): already done.
      if seen.executeQuery().next() then Some(removal)
      else
        val r = c.prepareStatement("INSERT INTO removals (id, recipe_id) VALUES (?, ?)")
        r.setString(1, removal); r.setString(2, recipeId)
        r.executeUpdate()
        val keep = c.prepareStatement(
          s"""INSERT INTO removed_parts (removal_id, $PartColumns)
             |SELECT ?, ${PartColumns.split(", ").map("p." + _).mkString(", ")} FROM parts p JOIN items i ON i.id = p.item_id
             |WHERE p.recipe_id = ? AND $OpenItem""".stripMargin
        )
        keep.setString(1, removal); keep.setString(2, recipeId)
        if keep.executeUpdate() == 0 then
          val undo = c.prepareStatement("DELETE FROM removals WHERE id = ?")
          undo.setString(1, removal); undo.executeUpdate()
          None
        else
          val gone = dropEmpty(c, deleteRecipeParts(c, recipeId))
          val note = c.prepareStatement("INSERT INTO removed_items (removal_id, item_id) VALUES (?, ?)")
          gone.foreach { id => note.setString(1, removal); note.setString(2, id); note.executeUpdate() }
          Some(removal)
    }

  /** Undo for [[removeRecipe]]: the recipe's amounts as they were before it, and its rows back.
    * Whatever the recipe has on the list now is replaced, as re-adding would.
    */
  def restore(removalId: String): Task[Either[Problem, String]] =
    db.tx("restore-recipe") { c =>
      lock(c, GroceriesId)
      val find = c.prepareStatement("SELECT recipe_id FROM removals WHERE id = ? AND undone_at IS NULL FOR UPDATE")
      find.setString(1, removalId)
      val rs = find.executeQuery()
      if !rs.next() then Left(Problem.NotFound("removal"))
      else
        val recipeId = rs.getString(1)
        val now      = deleteRecipeParts(c, recipeId)
        val back     = c.prepareStatement(
          "UPDATE items SET deleted_at = NULL WHERE bought_trip IS NULL AND id IN (SELECT item_id FROM removed_items WHERE removal_id = ?)"
        )
        back.setString(1, removalId); back.executeUpdate()
        val parts = c.prepareStatement(
          s"""INSERT INTO parts ($PartColumns) SELECT $PartColumns FROM removed_parts WHERE removal_id = ?
             |ON CONFLICT (id) DO NOTHING""".stripMargin
        )
        parts.setString(1, removalId); parts.executeUpdate()
        dropEmpty(c, now)
        val done = c.prepareStatement("UPDATE removals SET undone_at = now() WHERE id = ?")
        done.setString(1, removalId); done.executeUpdate()
        Right(recipeId)
    }

  private val PartColumns = "id, item_id, source, added_by, recipe_id, recipe_title, amount, unit, added_at"
  private val OpenItem    = "NOT i.checked AND i.deleted_at IS NULL AND i.bought_trip IS NULL"

  /** Deletes the recipe's parts on open (unchecked, not bought or removed) rows; the rows touched. */
  private def deleteRecipeParts(c: Connection, recipeId: String): List[String] =
    val s = c.prepareStatement(
      s"""DELETE FROM parts p USING items i WHERE p.item_id = i.id AND p.recipe_id = ? AND $OpenItem RETURNING i.id""".stripMargin
    )
    s.setString(1, recipeId)
    rows(s.executeQuery())(_.getString(1)).distinct

  /** Of these rows, the ones with no parts left are removed; those ids. */
  private def dropEmpty(c: Connection, itemIds: List[String]): List[String] =
    val empty = c.prepareStatement(
      "UPDATE items SET deleted_at = now() WHERE id = ? AND deleted_at IS NULL AND NOT EXISTS (SELECT 1 FROM parts WHERE item_id = ?)"
    )
    itemIds.filter { id => empty.setString(1, id); empty.setString(2, id); empty.executeUpdate() == 1 }

  /** How many open Groceries items have this recipe's amounts in them. */
  def recipeStatus(recipeId: String): Task[Int] =
    db("recipe-status") { c =>
      val s = c.prepareStatement(
        """SELECT count(DISTINCT i.id) FROM parts p JOIN items i ON i.id = p.item_id
          |WHERE p.recipe_id = ? AND i.list_id = ? AND i.deleted_at IS NULL AND i.bought_trip IS NULL""".stripMargin
      )
      s.setString(1, recipeId); s.setString(2, GroceriesId)
      val rs = s.executeQuery()
      rs.next(); rs.getInt(1)
    }

  private def rows[A](rs: ResultSet)(read: ResultSet => A): List[A] =
    val b = List.newBuilder[A]
    while rs.next() do b += read(rs)
    b.result()

/** How people are named on a row: the first part of their email, capitalized ("Ana"). */
object People:
  def firstName(email: String): String =
    val local = email.takeWhile(_ != '@').split("[._+-]").headOption.getOrElse("").filter(_.isLetterOrDigit)
    if local.isEmpty then email else local.head.toUpper +: local.tail
