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
      val rs = c.createStatement().executeQuery(s"$SummaryColumns FROM lists l ORDER BY l.archived, l.kind <> 'groceries', lower(l.name)")
      rows(rs)(summary)
    }

  /** The open count and a preview: the first few still to get, in the order they were added. */
  private val SummaryColumns =
    """SELECT l.id, l.name, l.kind, l.archived,
      |  (SELECT count(*) FROM items i WHERE i.list_id = l.id AND i.deleted_at IS NULL AND i.bought_trip IS NULL AND NOT i.checked),
      |  (SELECT string_agg(x.name, ', ' ORDER BY x.created_at, x.id) FROM (
      |     SELECT i.name, i.created_at, i.id FROM items i
      |     WHERE i.list_id = l.id AND i.deleted_at IS NULL AND i.bought_trip IS NULL AND NOT i.checked
      |     ORDER BY i.created_at, i.id LIMIT 4) x)""".stripMargin

  private def summary(rs: ResultSet): ListSummary =
    val kind = rs.getString(3)
    ListSummary(rs.getString(1), rs.getString(2), kind == Kind.Groceries, rs.getBoolean(4), rs.getInt(5), kind, Option(rs.getString(6)).getOrElse(""))

  private def findList(c: Connection, id: String): Option[ListSummary] =
    val s = c.prepareStatement(s"$SummaryColumns FROM lists l WHERE l.id = ?")
    s.setString(1, id)
    val rs = s.executeQuery()
    Option.when(rs.next())(summary(rs))

  /** A new list with the phone's id; sending it again changes nothing. */
  def createList(id: String, name: String, kind: String = Kind.Shopping): Task[Unit] =
    db("create-list") { c =>
      val s = c.prepareStatement("INSERT INTO lists (id, name, kind) VALUES (?, ?, ?) ON CONFLICT (id) DO NOTHING")
      s.setString(1, id); s.setString(2, name); s.setString(3, kind)
      s.executeUpdate()
      ()
    }

  /** A list's look changes; its items stay as they are (a gift keeps its person, an item its section). */
  def setKind(id: String, kind: String): Task[Either[Problem, Unit]] =
    db("list-kind") { c =>
      custom(c, id).map { _ =>
        val s = c.prepareStatement("UPDATE lists SET kind = ? WHERE id = ?")
        s.setString(1, kind); s.setString(2, id)
        s.executeUpdate()
        ()
      }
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

  private final case class ItemRow(id: String, name: String, key: String, section: String, note: String, addedBy: String, checked: Boolean, created: Timestamp, group: String, checkedAt: Option[Timestamp])
  private final case class PartRow(itemId: String, source: String, addedBy: Option[String], recipeId: Option[String], recipeTitle: Option[String], amount: Option[Double], unit: Option[String])

  /** The list ready to draw for `me`, in the walk order of its store ([[Walk]]), rows by name. */
  def view(listId: String, me: String): Task[Option[ListView]] =
    db("view")(c => findList(c, listId).map(viewOf(c, _, me)))

  private def viewOf(c: Connection, list: ListSummary, me: String): ListView =
    val s = c.prepareStatement(
      """SELECT id, name, key, section, note, added_by, checked, created_at, grp, checked_at FROM items
        |WHERE list_id = ? AND deleted_at IS NULL AND bought_trip IS NULL""".stripMargin
    )
    s.setString(1, list.id)
    val items = rows(s.executeQuery())(rs =>
      ItemRow(rs.getString(1), rs.getString(2), rs.getString(3), rs.getString(4), rs.getString(5), rs.getString(6), rs.getBoolean(7),
        rs.getTimestamp(8), rs.getString(9), Option(rs.getTimestamp(10)))
    )
    val p = c.prepareStatement(
      """SELECT p.item_id, p.source, p.added_by, p.recipe_id, p.recipe_title, p.amount, p.unit FROM parts p JOIN items i ON i.id = p.item_id
        |WHERE i.list_id = ? AND i.deleted_at IS NULL AND i.bought_trip IS NULL ORDER BY p.added_at, p.id""".stripMargin
    )
    p.setString(1, list.id)
    val parts = rows(p.executeQuery())(rs =>
      PartRow(rs.getString(1), rs.getString(2), Option(rs.getString(3)), Option(rs.getString(4)), Option(rs.getString(5)), Option(rs.getObject(6)).map(_.asInstanceOf[Number].doubleValue), Option(rs.getString(7)))
    ).groupBy(_.itemId)
    if Kind.storeLike(list.kind) then storeView(c, list, items, parts, me) else plainView(list, items, parts, me)

  /** Groceries and shopping lists: sections in the store's walk order, aisles during a trip. */
  private def storeView(c: Connection, list: ListSummary, items: List[ItemRow], parts: Map[String, List[PartRow]], me: String): ListView =
    val trip     = openTrip(c, list.id)
    // The open trip's store, else where this list was last shopped for: its order still helps.
    val store    = trip.flatMap(_.store).orElse(lastStore(c, list.id))
    val shopping = trip.exists(_.store.isDefined)
    val locked   = store.fold(Map.empty[String, Int])(aisles(c, _))
    val skipped  = store.filter(_ => shopping).fold(Set.empty[String])(skips(c, _))
    val byName   = Ordering.by[ItemRow, (String, Long)](i => (i.name.toLowerCase, i.created.getTime))
    val drawn    = items.sorted(using byName).map { i =>
      val aisle = locked.get(i.key)
      row(i, parts.getOrElse(i.id, Nil), me, aisle, aisleInDetail = !shopping, ask = shopping && aisle.isEmpty && !skipped(i.key))
    }
    ListView(
      list = list.copy(open = items.count(!_.checked)),
      sections = Walk.groups(drawn, store.fold(Map.empty)(learned(c, _)), byAisle = shopping),
      trip = trip,
      checked = items.count(_.checked),
      store = store,
    )

  /** Packing, gifts and to-dos: no sections, aisles or trips.
    *   - Packing: one group, by name, ticked rows staying in place (Uncheck all for the next trip).
    *   - Gifts: a group per person ("Ana: scarf"), people by name, "Anyone" last; rows as added.
    *   - To-do: one group, still-to-do rows as added, then the done ones in the order they were
    *     done (the page folds those under "Done").
    * A group with no heading has the name "".
    */
  private def plainView(list: ListSummary, items: List[ItemRow], parts: Map[String, List[PartRow]], me: String): ListView =
    def draw(is: List[ItemRow]) = is.map(i => row(i, parts.getOrElse(i.id, Nil), me, None, aisleInDetail = false, ask = false))
    val added  = Ordering.by[ItemRow, (Long, String)](i => (i.created.getTime, i.id))
    val byName = Ordering.by[ItemRow, (String, Long)](i => (i.name.toLowerCase, i.created.getTime))
    val groups = list.kind match
      case Kind.Gifts =>
        val people = items.groupBy(_.group.trim.toLowerCase).toList.map { (key, is) =>
          val sorted = is.sorted(using added)
          (key.isEmpty, key, SectionView(if key.isEmpty then Anyone else sorted.head.group.trim, draw(sorted)))
        }
        people.sortBy((none, key, _) => (none, key)).map(_._3)
      case Kind.Todo =>
        val (done, open) = items.partition(_.checked)
        val doneOrder    = Ordering.by[ItemRow, (Long, Long)](i => (i.checkedAt.fold(0L)(_.getTime), i.created.getTime))
        List(SectionView("", draw(open.sorted(using added) ++ done.sorted(using doneOrder))))
      case _ => List(SectionView("", draw(items.sorted(using byName))))
    ListView(
      list = list.copy(open = items.count(!_.checked)),
      sections = groups.filter(_.rows.nonEmpty),
      trip = None,
      checked = items.count(_.checked),
      store = None,
    )

  private def row(i: ItemRow, parts: List[PartRow], me: String, aisle: Option[Int], aisleInDetail: Boolean, ask: Boolean): Row =
    val amount  = Quantities.total(parts.map(p => Quantities.Part(p.amount, p.unit)))
    val sources = parts.flatMap(_.recipeTitle).distinct
    val recipes = parts.flatMap(p => p.recipeId.zip(p.recipeTitle)).distinctBy(_._1).map(RecipeRef(_, _))
    val adders  = (i.addedBy :: parts.filter(_.source == "manual").flatMap(_.addedBy)).distinct
    val others  = adders.filterNot(_.equalsIgnoreCase(me)).map(People.firstName)
    // Under its "Aisle N" heading during a trip the aisle goes without saying.
    val where   = aisle.filter(_ => aisleInDetail).map(n => s"Aisle $n").toList
    val detail  = (amount :: where ++ sources ++ others).filter(_.nonEmpty).mkString(" · ")
    Row(i.id, i.name, amount, detail, sources, People.firstName(i.addedBy), i.note, i.section, i.checked, recipes, aisle, ask)

  /** The store of the list's latest finished trip that had one. */
  private def lastStore(c: Connection, listId: String): Option[String] =
    val s = c.prepareStatement(
      "SELECT store FROM trips WHERE list_id = ? AND done_at IS NOT NULL AND store IS NOT NULL ORDER BY done_at DESC LIMIT 1"
    )
    s.setString(1, listId)
    val rs = s.executeQuery()
    Option.when(rs.next())(rs.getString(1))

  /** Item key to locked aisle, at one store. */
  private def aisles(c: Connection, store: String): Map[String, Int] =
    val s = c.prepareStatement("SELECT key, aisle FROM aisle_locks WHERE store = ?")
    s.setString(1, store)
    rows(s.executeQuery())(rs => rs.getString(1) -> rs.getInt(2)).toMap

  /** Section to learned rank (0 first, 1 last), at one store. */
  private def learned(c: Connection, store: String): Map[String, Double] =
    val s = c.prepareStatement("SELECT section, avg_rank FROM store_orders WHERE store = ?")
    s.setString(1, store)
    rows(s.executeQuery())(rs => rs.getString(1) -> rs.getDouble(2)).toMap

  private def skips(c: Connection, store: String): Set[String] =
    val s = c.prepareStatement("SELECT key FROM aisle_skips WHERE store = ?")
    s.setString(1, store)
    rows(s.executeQuery())(_.getString(1)).toSet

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
        case Some(list) =>
          // On a gift list "Ana: scarf, lego" is two gifts for Ana: a person carries on to the next pieces.
          pieces.foldLeft("") { (lastFor, piece) =>
            val (group, entry) = ListStore.read(list.kind, piece.text, lastFor)
            if !exists(c, "parts", piece.id) && !exists(c, "items", piece.id) && entry.key.nonEmpty then
              val itemId = openItem(c, listId, entry.key, group).getOrElse {
                // clock_timestamp, not now(): pieces added together keep the order they were typed in.
                val s = c.prepareStatement(
                  "INSERT INTO items (id, list_id, name, key, section, added_by, grp, created_at) VALUES (?, ?, ?, ?, ?, ?, ?, clock_timestamp())"
                )
                s.setString(1, piece.id); s.setString(2, listId); s.setString(3, entry.name); s.setString(4, entry.key)
                s.setString(5, sectionFor(c, entry.key)); s.setString(6, by); s.setString(7, group)
                s.executeUpdate()
                piece.id
              }
              insertPart(c, piece.id, itemId, "manual", Some(by), None, None, entry)
            group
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

  /** The unchecked item with this key (for this person, on a gift list) on the list, if any (a
    * checked one starts a new line).
    */
  private def openItem(c: Connection, listId: String, key: String, group: String = ""): Option[String] =
    val s = c.prepareStatement(
      """SELECT id FROM items WHERE list_id = ? AND key = ? AND lower(grp) = lower(?) AND NOT checked AND deleted_at IS NULL AND bought_trip IS NULL
        |ORDER BY created_at LIMIT 1""".stripMargin
    )
    s.setString(1, listId); s.setString(2, key); s.setString(3, group)
    val rs = s.executeQuery()
    Option.when(rs.next())(rs.getString(1))

  /** The section each key would go under if added now (for the share screen's preview). */
  def sectionsFor(keys: List[String]): Task[Map[String, String]] =
    db("sections-for") { c => keys.distinct.map(k => k -> sectionFor(c, k)).toMap }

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

  /** Uncheck all (a packing list, ready for the next trip): the ids it unchecked, for Undo. */
  def uncheckAll(listId: String): Task[Either[Problem, List[String]]] =
    db.tx("uncheck-all") { c =>
      findList(c, listId) match
        case None => Left(Problem.NotFound("list"))
        case Some(_) =>
          val s = c.prepareStatement(
            """UPDATE items SET checked = false, checked_by = NULL, checked_at = NULL
              |WHERE list_id = ? AND checked AND deleted_at IS NULL AND bought_trip IS NULL RETURNING id""".stripMargin
          )
          s.setString(1, listId)
          Right(rows(s.executeQuery())(_.getString(1)).sorted)
    }

  /** Undo for [[uncheckAll]]: these rows of the list ticked again (others are left alone). */
  def checkAll(listId: String, ids: List[String], by: String): Task[Either[Problem, Unit]] =
    db.tx("check-all") { c =>
      findList(c, listId) match
        case None => Left(Problem.NotFound("list"))
        case Some(_) =>
          val s = c.prepareStatement(
            """UPDATE items SET checked = true, checked_by = ?, checked_at = now()
              |WHERE id = ? AND list_id = ? AND NOT checked AND deleted_at IS NULL AND bought_trip IS NULL""".stripMargin
          )
          ids.foreach { id => s.setString(1, by); s.setString(2, id); s.setString(3, listId); s.executeUpdate() }
          Right(())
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

  /** Starts shopping at `store` (the list's open trip moves there if there already is one). The
    * trip's id comes back: `tripId`, or the open trip's.
    */
  def startTrip(listId: String, tripId: String, store: String, by: String): Task[Either[Problem, String]] =
    db.tx("start-trip") { c =>
      findList(c, listId) match
        case None => Left(Problem.NotFound("list"))
        case Some(_) =>
          openTrip(c, listId) match
            case Some(t) =>
              val u = c.prepareStatement("UPDATE trips SET store = ? WHERE id = ?")
              u.setString(1, store); u.setString(2, t.id)
              u.executeUpdate()
              Right(t.id)
            case None =>
              val s = c.prepareStatement(
                "INSERT INTO trips (id, list_id, store, started_by) VALUES (?, ?, ?, ?) ON CONFLICT (id) DO NOTHING"
              )
              s.setString(1, tripId); s.setString(2, listId); s.setString(3, store); s.setString(4, by)
              s.executeUpdate()
              Right(tripId)
    }

  /** True the first time it's asked for a trip: the "someone's shopping" heads-up goes out once
    * per trip, however often the start is sent (the Outbox replaying it, a store change).
    */
  def claimHeadsUp(tripId: String): Task[Boolean] =
    db("heads-up") { c =>
      val s = c.prepareStatement("INSERT INTO heads_ups (trip_id) VALUES (?) ON CONFLICT DO NOTHING")
      s.setString(1, tripId)
      s.executeUpdate() == 1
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
          store.foreach(learn(c, _, Walk.ranks(bought.map(_._4)), forward = true))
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
          // Take back what this trip taught the store: the same lesson, from the same check events.
          store.foreach { st =>
            val e = c.prepareStatement("SELECT section FROM check_events WHERE trip_id = ? ORDER BY seq")
            e.setString(1, tripId)
            learn(c, st, Walk.ranks(rows(e.executeQuery())(_.getString(1))), forward = false)
          }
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

  /** Adds one trip's ranks to the store's running averages, or (forward = false) takes them back
    * out exactly, so Undo of Done shopping leaves the store as it was.
    */
  private def learn(c: Connection, store: String, ranks: List[(String, Double)], forward: Boolean): Unit =
    val add = c.prepareStatement(
      """INSERT INTO store_orders (store, section, avg_rank, samples) VALUES (?, ?, ?, 1)
        |ON CONFLICT (store, section) DO UPDATE SET
        |  avg_rank = (store_orders.avg_rank * store_orders.samples + excluded.avg_rank) / (store_orders.samples + 1),
        |  samples = store_orders.samples + 1""".stripMargin
    )
    val back = c.prepareStatement(
      """UPDATE store_orders SET
        |  avg_rank = CASE WHEN samples > 1 THEN (avg_rank * samples - ?) / (samples - 1) ELSE avg_rank END,
        |  samples = samples - 1
        |WHERE store = ? AND section = ?""".stripMargin
    )
    ranks.foreach { (section, rank) =>
      if forward then { add.setString(1, store); add.setString(2, section); add.setDouble(3, rank); add.executeUpdate() }
      else { back.setDouble(1, rank); back.setString(2, store); back.setString(3, section); back.executeUpdate() }
    }
    if !forward then
      val gone = c.prepareStatement("DELETE FROM store_orders WHERE store = ? AND samples <= 0")
      gone.setString(1, store); gone.executeUpdate()
    ()

  // ---- aisles -----------------------------------------------------------------------------

  /** Locks the item's aisle at `store` (None unlocks it); either way a Skip there is forgotten,
    * so an unlocked item is asked about again. The item's list comes back. Sending it again
    * changes nothing. The store is matched whatever its capitals.
    */
  def setAisle(itemId: String, store: String, aisle: Option[Int]): Task[Either[Problem, String]] =
    db.tx("set-aisle") { c =>
      itemKey(c, itemId).map { (key, listId) =>
        val at = canonicalStore(c, store)
        val forget = c.prepareStatement("DELETE FROM aisle_skips WHERE store = ? AND key = ?")
        forget.setString(1, at); forget.setString(2, key); forget.executeUpdate()
        aisle match
          case Some(n) =>
            val s = c.prepareStatement(
              "INSERT INTO aisle_locks (store, key, aisle) VALUES (?, ?, ?) ON CONFLICT (store, key) DO UPDATE SET aisle = excluded.aisle"
            )
            s.setString(1, at); s.setString(2, key); s.setInt(3, n); s.executeUpdate()
          case None =>
            val s = c.prepareStatement("DELETE FROM aisle_locks WHERE store = ? AND key = ?")
            s.setString(1, at); s.setString(2, key); s.executeUpdate()
        listId
      }
    }

  /** Skip on the aisle prompt: this item isn't asked about again at this store (an aisle set
    * later from its Sheet still locks). Sending it again changes nothing.
    */
  def skipAisle(itemId: String, store: String): Task[Either[Problem, String]] =
    db.tx("skip-aisle") { c =>
      itemKey(c, itemId).map { (key, listId) =>
        val s = c.prepareStatement("INSERT INTO aisle_skips (store, key) VALUES (?, ?) ON CONFLICT DO NOTHING")
        s.setString(1, canonicalStore(c, store)); s.setString(2, key); s.executeUpdate()
        listId
      }
    }

  private def itemKey(c: Connection, itemId: String): Either[Problem, (String, String)] =
    val s = c.prepareStatement("SELECT key, list_id FROM items WHERE id = ?")
    s.setString(1, itemId)
    val rs = s.executeQuery()
    if rs.next() then Right((rs.getString(1), rs.getString(2))) else Left(Problem.NotFound("item"))

  private def canonicalStore(c: Connection, name: String): String =
    val q = c.prepareStatement("SELECT name FROM stores WHERE lower(name) = lower(?)")
    q.setString(1, name)
    val rs = q.executeQuery()
    if rs.next() then rs.getString(1) else name

  // ---- stores and suggestions -------------------------------------------------------------

  def stores: Task[List[String]] =
    db("stores")(c => rows(c.createStatement().executeQuery("SELECT name FROM stores ORDER BY lower(name)"))(_.getString(1)))

  /** The stores whose spot is saved ("I'm at this store"), by name. */
  def located: Task[List[String]] =
    db("stores-located")(c => rows(c.createStatement().executeQuery("SELECT name FROM stores WHERE lat IS NOT NULL ORDER BY lower(name)"))(_.getString(1)))

  def spots: Task[List[Places.Spot]] =
    db("store-spots")(c => rows(c.createStatement().executeQuery("SELECT name, lat, lng, accuracy_m FROM stores WHERE lat IS NOT NULL"))(r =>
      Places.Spot(r.getString(1), r.getDouble(2), r.getDouble(3), r.getDouble(4))
    ))

  /** Saves (or replaces) where a store is, adding the store if it's new; its stored spelling. */
  def locate(name: String, lat: Double, lng: Double, accuracy: Double, by: String): Task[String] =
    addStore(name, by).flatMap(saved =>
      db("locate-store") { c =>
        val s = c.prepareStatement("UPDATE stores SET lat = ?, lng = ?, accuracy_m = ?, located_at = now() WHERE name = ?")
        s.setDouble(1, lat); s.setDouble(2, lng); s.setDouble(3, accuracy); s.setString(4, saved)
        s.executeUpdate()
        saved
      }
    )

  /** Forgets where a store is (the store stays). */
  def unlocate(name: String): Task[Unit] =
    db("unlocate-store") { c =>
      val s = c.prepareStatement("UPDATE stores SET lat = NULL, lng = NULL, accuracy_m = NULL, located_at = NULL WHERE lower(name) = lower(?)")
      s.setString(1, name)
      s.executeUpdate(): Unit
    }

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

object ListStore:
  /** A typed piece as a list of `kind` keeps it: who it's for (gift lists; `lastFor` when no
    * "Name:" is given) and the entry. Store lists read amounts ("2 cups flour"); the others keep
    * the text as typed ("Call the vet at 3" stays whole).
    */
  def read(kind: String, text: String, lastFor: String = ""): (String, Entry) =
    val clean = text.trim.replaceAll("\\s+", " ")
    def plain(t: String) = Entry(t, Entry.key(t), None, None)
    kind match
      case k if Kind.storeLike(k) => ("", Entry.parse(clean))
      case Kind.Gifts =>
        forWhom(clean) match
          case Some((who, what)) => (who, plain(what))
          case None              => (lastFor, plain(clean))
      case _ => ("", plain(clean))

/** How people are named on a row: the first part of their email, capitalized ("Ana"). */
object People:
  def firstName(email: String): String =
    val local = email.takeWhile(_ != '@').split("[._+-]").headOption.getOrElse("").filter(_.isLetterOrDigit)
    if local.isEmpty then email else local.head.toUpper +: local.tail
