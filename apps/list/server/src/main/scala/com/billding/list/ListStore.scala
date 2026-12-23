package com.billding.list

import com.billding.platform.text.*
import com.augustnagro.magnum.*
import com.billding.list.Api.*
import com.billding.platform.db.Sql
import com.billding.platform.db.Pg.given
import zio.*

import java.time.Instant
import javax.sql.DataSource

/** Why a change wasn't made, in words for the person. */
enum Problem(val message: String):
  case NotFound(what: String) extends Problem(s"No such $what.")
  case NotAllowed(why: String) extends Problem(why)

/** The lists in the `list` schema. Everything a person can undo is kept (deleted_at, bought_trip),
  * so undo is setting a column back, and a replayed write with the same id finds its row.
  */
final class ListStore(ds: DataSource):
  import ListStore.Rows.*

  private val db = Sql(ds, "list")

  /** The Groceries row comes with the schema; this puts it back if it ever went missing. */
  def ensureGroceries: Task[Unit] =
    db.connect("groceries") {
      sql"INSERT INTO lists (id, name, kind) VALUES ($GroceriesId, 'Groceries', 'groceries') ON CONFLICT (id) DO NOTHING".update.run()
    }.unit

  // ---- lists ------------------------------------------------------------------------------

  /** Groceries first, then the others by name; archived ones last. */
  def lists: Task[List[ListSummary]] =
    db.connect("lists") {
      sql"$SummaryColumns FROM lists l ORDER BY l.archived, l.kind <> 'groceries', lower(l.name)".query[SummaryRow].run().map(_.summary).toList
    }

  private def findList(id: String)(using DbCon): Option[ListSummary] =
    sql"$SummaryColumns FROM lists l WHERE l.id = $id".query[SummaryRow].run().headOption.map(_.summary)

  /** A new list with the phone's id; sending it again changes nothing. */
  def createList(id: String, name: String, kind: String = Kind.Shopping): Task[Unit] =
    db.connect("create-list")(sql"INSERT INTO lists (id, name, kind) VALUES ($id, $name, $kind) ON CONFLICT (id) DO NOTHING".update.run()).unit

  /** A list's look changes; its items stay as they are (a gift keeps its person, an item its section). */
  def setKind(id: String, kind: String): Task[Either[Problem, Unit]] =
    db.connect("list-kind")(custom(id).map(_ => sql"UPDATE lists SET kind = $kind WHERE id = $id".update.run(): Unit))

  private def custom(id: String)(using DbCon): Either[Problem, ListSummary] =
    findList(id) match
      case None                    => Left(Problem.NotFound("list"))
      case Some(l) if l.groceries  => Left(Problem.NotAllowed("Groceries is always here, just as it is."))
      case Some(l)                 => Right(l)

  def rename(id: String, name: String): Task[Either[Problem, Unit]] =
    db.connect("rename-list")(custom(id).map(_ => sql"UPDATE lists SET name = $name WHERE id = $id".update.run(): Unit))

  /** Archiving is how a list goes away (and Undo brings it back); Groceries never does. */
  def setArchived(id: String, archived: Boolean): Task[Either[Problem, Unit]] =
    db.connect("archive-list")(custom(id).map(_ => sql"UPDATE lists SET archived = $archived WHERE id = $id".update.run(): Unit))

  // ---- the list view ----------------------------------------------------------------------

  /** The list ready to draw for `me`, in the walk order of its store ([[Walk]]), rows by name. */
  def view(listId: String, me: String): Task[Option[ListView]] =
    db.connect("view")(findList(listId).map(viewOf(_, me)))

  /** A short text that differs after any change to what the list's page shows, whichever app made
    * it: `xmin` is the transaction that last wrote a row. Empty when there's no such list.
    */
  def look(listId: String): Task[String] =
    db.connect("look") {
      sql"""SELECT md5(concat_ws('/', l.xmin,
              (SELECT string_agg(i.id || ' ' || i.xmin, ',' ORDER BY i.id) FROM items i
               WHERE i.list_id = l.id AND i.deleted_at IS NULL AND i.bought_trip IS NULL),
              (SELECT string_agg(p.id || ' ' || p.xmin, ',' ORDER BY p.id) FROM parts p JOIN items i ON i.id = p.item_id
               WHERE i.list_id = l.id AND i.deleted_at IS NULL AND i.bought_trip IS NULL),
              (SELECT string_agg(t.id || ' ' || t.xmin, ',' ORDER BY t.id) FROM trips t WHERE t.list_id = l.id AND t.done_at IS NULL),
              (SELECT string_agg(a.store || ' ' || a.key || ' ' || a.xmin, ',' ORDER BY a.store, a.key) FROM aisle_locks a),
              (SELECT string_agg(s.store || ' ' || s.key, ',' ORDER BY s.store, s.key) FROM aisle_skips s)))
            FROM lists l WHERE l.id = $listId""".query[String].run().headOption.getOrElse("")
    }

  private def viewOf(list: ListSummary, me: String)(using DbCon): ListView =
    val items = sql"""SELECT $ItemColumns FROM items WHERE list_id = ${list.id} AND deleted_at IS NULL AND bought_trip IS NULL"""
      .query[ItemRow].run().toList
    val parts = sql"""SELECT $PartViewColumns FROM parts p JOIN items i ON i.id = p.item_id
                      WHERE i.list_id = ${list.id} AND i.deleted_at IS NULL AND i.bought_trip IS NULL ORDER BY p.added_at, p.id"""
      .query[PartRow].run().toList.groupBy(_.itemId)
    if Kind.storeLike(list.kind) then storeView(list, items, parts, me) else plainView(list, items, parts, me)

  /** Groceries and shopping lists: sections in the store's walk order, aisles during a trip. */
  private def storeView(list: ListSummary, items: List[ItemRow], parts: Map[String, List[PartRow]], me: String)(using DbCon): ListView =
    val trip     = openTrip(list.id)
    // The open trip's store, else where this list was last shopped for: its order still helps.
    val store    = trip.flatMap(_.store).orElse(lastStore(list.id))
    val shopping = trip.exists(_.store.isDefined)
    val locked   = store.fold(Map.empty[String, Int])(aisles)
    val skipped  = store.filter(_ => shopping).fold(Set.empty[String])(skips)
    val byName   = Ordering.by[ItemRow, (String, Long)](i => (i.name.toLowerCase, i.created.toEpochMilli))
    val drawn    = items.sorted(using byName).map { i =>
      val aisle = locked.get(i.key)
      row(i, parts.getOrElse(i.id, Nil), me, aisle, aisleInDetail = !shopping || i.checked, ask = shopping && aisle.isEmpty && !skipped(i.key))
    }
    ListView(
      list = list.copy(open = items.count(!_.checked)),
      sections = Walk.groups(drawn, store.fold(Map.empty)(learned), byAisle = shopping),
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
    val added  = Ordering.by[ItemRow, (Long, String)](i => (i.created.toEpochMilli, i.id))
    val byName = Ordering.by[ItemRow, (String, Long)](i => (i.name.toLowerCase, i.created.toEpochMilli))
    val groups = list.kind match
      case Kind.Gifts =>
        val people = items.groupBy(_.group.trim.toLowerCase).toList.map { (key, is) =>
          val sorted = is.sorted(using added)
          (key.isEmpty, key, SectionView(if key.isEmpty then Anyone else sorted.head.group.trim, draw(sorted)))
        }
        people.sortBy((none, key, _) => (none, key)).map(_._3)
      case Kind.Todo =>
        val (done, open) = items.partition(_.checked)
        val doneOrder    = Ordering.by[ItemRow, (Long, Long)](i => (i.checkedAt.fold(0L)(_.toEpochMilli), i.created.toEpochMilli))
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
    val others  = adders.filterNot(_.equalsIgnoreCase(me)).map(EmailAddress.firstName)
    // Under its "Aisle N" heading during a trip the aisle goes without saying (checked ones leave it for Done).
    val where   = aisle.filter(_ => aisleInDetail).map(n => s"Aisle $n").toList
    val detail  = Phrase.dotted(amount :: where ++ sources ++ others*)
    Row(i.id, i.name, amount, detail, sources, EmailAddress.firstName(i.addedBy), i.note, i.section, i.checked, recipes, aisle, ask)

  /** The store of the list's latest finished trip that had one. */
  private def lastStore(listId: String)(using DbCon): Option[String] =
    sql"SELECT store FROM trips WHERE list_id = $listId AND done_at IS NOT NULL AND store IS NOT NULL ORDER BY done_at DESC LIMIT 1"
      .query[String].run().headOption

  /** Item key to locked aisle, at one store. */
  private def aisles(store: String)(using DbCon): Map[String, Int] =
    sql"SELECT key, aisle FROM aisle_locks WHERE store = $store".query[(String, Int)].run().toMap

  /** Section to learned rank (0 first, 1 last), at one store. */
  private def learned(store: String)(using DbCon): Map[String, Double] =
    sql"SELECT section, avg_rank FROM store_orders WHERE store = $store".query[(String, Double)].run().toMap

  private def skips(store: String)(using DbCon): Set[String] =
    sql"SELECT key FROM aisle_skips WHERE store = $store".query[String].run().toSet

  private def openTrip(listId: String)(using DbCon): Option[Trip] =
    sql"SELECT id, store, started_by, started_at FROM trips WHERE list_id = $listId AND done_at IS NULL"
      .query[TripRow].run().headOption.map(_.trip)

  // ---- items ------------------------------------------------------------------------------

  /** Each piece parsed and merged into an unchecked item with the same name on this list, or a
    * new line (with the piece's id). A piece already saved (same id) is skipped.
    */
  def add(listId: String, pieces: List[Piece], by: String): Task[Either[Problem, Unit]] =
    db.transact("add") {
      lock(listId)
      findList(listId) match
        case None => Left(Problem.NotFound("list"))
        case Some(list) =>
          // On a gift list "Ana: scarf, lego" is two gifts for Ana: a person carries on to the next pieces.
          pieces.foldLeft("") { (lastFor, piece) =>
            val (group, entry) = ListStore.read(list.kind, piece.text, lastFor)
            if !exists(Parts, piece.id) && !exists(Items, piece.id) && entry.key.nonEmpty then
              val itemId = openItem(listId, entry.key, group).getOrElse {
                // clock_timestamp, not now(): pieces added together keep the order they were typed in.
                sql"""INSERT INTO items (id, list_id, name, key, section, added_by, grp, created_at)
                      VALUES (${piece.id}, $listId, ${entry.name}, ${entry.key}, ${sectionFor(entry.key)}, $by, $group, clock_timestamp())"""
                  .update.run()
                piece.id
              }
              insertPart(piece.id, itemId, "manual", Some(by), None, None, entry)
            group
          }
          Right(())
    }

  /** Adds to one list take turns, so two quick adds of "flour" still make one row. */
  private def lock(listId: String)(using DbCon): Unit =
    sql"SELECT 1 FROM lists WHERE id = $listId FOR UPDATE".query[Int].run(): Unit

  private def exists(table: SqlLiteral, id: String)(using DbCon): Boolean =
    sql"SELECT 1 FROM $table WHERE id = $id".query[Int].run().nonEmpty

  /** The unchecked item with this key (for this person, on a gift list) on the list, if any (a
    * checked one starts a new line).
    */
  private def openItem(listId: String, key: String, group: String = "")(using DbCon): Option[String] =
    sql"""SELECT id FROM items WHERE list_id = $listId AND key = $key AND lower(grp) = lower($group)
            AND NOT checked AND deleted_at IS NULL AND bought_trip IS NULL
          ORDER BY created_at LIMIT 1""".query[String].run().headOption

  /** The section each key would go under if added now (for the share screen's preview). */
  def sectionsFor(keys: List[String]): Task[Map[String, String]] =
    db.connect("sections-for")(keys.distinct.map(k => k -> sectionFor(k)).toMap)

  private def sectionFor(key: String)(using DbCon): String =
    sql"SELECT section FROM section_overrides WHERE key = $key".query[String].run().headOption.getOrElse(SectionGuess.guess(key))

  private def insertPart(id: String, itemId: String, source: String, by: Option[String], recipeId: Option[String], recipeTitle: Option[String], e: Entry)(using DbCon): Unit =
    sql"""INSERT INTO parts (id, item_id, source, added_by, recipe_id, recipe_title, amount, unit)
          VALUES ($id, $itemId, $source, $by, $recipeId, $recipeTitle, ${e.amount}, ${e.unit})""".update.run(): Unit

  /** The list an item is on (deleted or bought ones too, for undo). */
  def listOf(itemId: String): Task[Option[String]] =
    db.connect("item-list")(sql"SELECT list_id FROM items WHERE id = $itemId".query[String].run().headOption)

  /** Name, note and section; a new section is remembered for the item's name. */
  def edit(itemId: String, change: ItemEdit): Task[Either[Problem, Unit]] =
    db.transact("edit") {
      sql"SELECT key FROM items WHERE id = $itemId AND deleted_at IS NULL".query[String].run().headOption match
        case None => Left(Problem.NotFound("item"))
        case Some(oldKey) =>
          change.name.foreach(n => sql"UPDATE items SET name = $n, key = ${Entry.key(n)} WHERE id = $itemId".update.run())
          change.note.foreach(n => sql"UPDATE items SET note = $n WHERE id = $itemId".update.run())
          change.section.foreach { sec =>
            sql"UPDATE items SET section = $sec WHERE id = $itemId".update.run()
            val key = change.name.map(Entry.key).getOrElse(oldKey)
            sql"""INSERT INTO section_overrides (key, section) VALUES ($key, $sec)
                  ON CONFLICT (key) DO UPDATE SET section = excluded.section, updated_at = now()""".update.run()
          }
          Right(())
    }

  /** Ticks or unticks an item; doing it twice is the same as once. */
  def setChecked(itemId: String, checked: Boolean, by: String): Task[Either[Problem, Unit]] =
    db.connect("check") {
      val changed =
        sql"""UPDATE items SET checked = $checked, checked_by = CASE WHEN $checked THEN $by END, checked_at = CASE WHEN $checked THEN now() END
              WHERE id = $itemId AND deleted_at IS NULL AND bought_trip IS NULL AND checked <> $checked""".update.run()
      if changed == 1 || live(itemId) then Right(()) else Left(Problem.NotFound("item"))
    }

  /** Uncheck all (a packing list, ready for the next trip): the ids it unchecked, for Undo. */
  def uncheckAll(listId: String): Task[Either[Problem, List[String]]] =
    db.transact("uncheck-all") {
      findList(listId) match
        case None => Left(Problem.NotFound("list"))
        case Some(_) =>
          Right(
            sql"""UPDATE items SET checked = false, checked_by = NULL, checked_at = NULL
                  WHERE list_id = $listId AND checked AND deleted_at IS NULL AND bought_trip IS NULL RETURNING id"""
              .returning[String].run().toList.sorted
          )
    }

  /** Undo for [[uncheckAll]]: these rows of the list ticked again (others are left alone). */
  def checkAll(listId: String, ids: List[String], by: String): Task[Either[Problem, Unit]] =
    db.transact("check-all") {
      findList(listId) match
        case None => Left(Problem.NotFound("list"))
        case Some(_) =>
          ids.foreach(id =>
            sql"""UPDATE items SET checked = true, checked_by = $by, checked_at = now()
                  WHERE id = $id AND list_id = $listId AND NOT checked AND deleted_at IS NULL AND bought_trip IS NULL""".update.run()
          )
          Right(())
    }

  private def live(itemId: String)(using DbCon): Boolean =
    sql"SELECT 1 FROM items WHERE id = $itemId AND deleted_at IS NULL AND bought_trip IS NULL".query[Int].run().nonEmpty

  /** Removes an item, or (deleted = false) puts it back. */
  def setDeleted(itemId: String, deleted: Boolean): Task[Either[Problem, Unit]] =
    db.connect("delete") {
      val to      = if deleted then DeletedNow else DeletedNot
      val changed = sql"UPDATE items SET deleted_at = $to WHERE id = $itemId".update.run()
      if changed == 1 then Right(()) else Left(Problem.NotFound("item"))
    }

  // ---- trips ------------------------------------------------------------------------------

  /** Starts shopping at `store` (the list's open trip moves there if there already is one). The
    * trip's id comes back: `tripId`, or the open trip's.
    */
  def startTrip(listId: String, tripId: String, store: String, by: String): Task[Either[Problem, String]] =
    db.transact("start-trip") {
      findList(listId) match
        case None => Left(Problem.NotFound("list"))
        case Some(_) =>
          openTrip(listId) match
            case Some(t) =>
              sql"UPDATE trips SET store = $store WHERE id = ${t.id}".update.run()
              Right(t.id)
            case None =>
              sql"INSERT INTO trips (id, list_id, store, started_by) VALUES ($tripId, $listId, $store, $by) ON CONFLICT (id) DO NOTHING".update.run()
              Right(tripId)
    }

  /** True the first time it's asked for a trip: the "someone's shopping" heads-up goes out once
    * per trip, however often the start is sent (the Outbox replaying it, a store change).
    */
  def claimHeadsUp(tripId: String): Task[Boolean] =
    db.connect("heads-up")(sql"INSERT INTO heads_ups (trip_id) VALUES ($tripId) ON CONFLICT DO NOTHING".update.run() == 1)

  /** Done shopping: every checked item goes into history with the trip's store and the time, in
    * the order it was checked (check events, for learning store order). With no trip started,
    * one is made for the record, with `givenId` (made on the phone) when there is one. The trip's
    * id comes back for Undo; sending it again for a trip that's done changes nothing.
    */
  def done(listId: String, by: String, givenId: Option[String] = None): Task[Either[Problem, (String, Int)]] =
    db.transact("done") {
      lazy val finished = givenId.exists(id =>
        sql"SELECT 1 FROM trips WHERE id = $id AND list_id = $listId AND done_at IS NOT NULL".query[Int].run().nonEmpty
      )
      findList(listId) match
        case None => Left(Problem.NotFound("list"))
        // Sent again (the phone's Outbox replaying it): that trip is already done.
        case Some(_) if openTrip(listId).isEmpty && finished => Right((givenId.get, 0))
        case Some(_) =>
          val (tripId, store) = openTrip(listId) match
            case Some(t) => (t.id, t.store)
            case None =>
              val id = givenId.getOrElse(java.util.UUID.randomUUID().toString)
              sql"INSERT INTO trips (id, list_id, store, started_by) VALUES ($id, $listId, NULL, $by)".update.run()
              (id, None)
          val bought =
            sql"""SELECT id, key, name, section FROM items WHERE list_id = $listId AND checked AND deleted_at IS NULL AND bought_trip IS NULL
                  ORDER BY checked_at, id""".query[(String, String, String, String)].run().toList
          bought.zipWithIndex.foreach { case ((id, key, name, section), seq) =>
            sql"""INSERT INTO history (trip_id, list_id, item_id, key, display_name, section, store)
                  VALUES ($tripId, $listId, $id, $key, $name, $section, $store)""".update.run()
            sql"INSERT INTO check_events (trip_id, seq, item_key, section) VALUES ($tripId, $seq, $key, $section)".update.run()
            sql"UPDATE items SET bought_trip = $tripId WHERE id = $id".update.run()
          }
          store.foreach(learn(_, Walk.ranks(bought.map(_._4)), forward = true))
          sql"UPDATE trips SET done_at = now() WHERE id = $tripId".update.run()
          Right((tripId, bought.size))
    }

  /** Undoes Done shopping: the items come back checked, their history and check events go, and the
    * trip is open again (unless another has started since). The list's id comes back.
    */
  def undoDone(tripId: String): Task[Either[Problem, String]] =
    db.transact("undo-done") {
      sql"SELECT list_id, store, done_at FROM trips WHERE id = $tripId".query[(String, Option[String], Option[Instant])].run().headOption match
        case None => Left(Problem.NotFound("trip"))
        case Some((listId, store, doneAt)) =>
          if doneAt.isDefined then
            // Take back what this trip taught the store: the same lesson, from the same check events.
            store.foreach { st =>
              val sections = sql"SELECT section FROM check_events WHERE trip_id = $tripId ORDER BY seq".query[String].run().toList
              learn(st, Walk.ranks(sections), forward = false)
            }
            sql"UPDATE items SET bought_trip = NULL WHERE bought_trip = $tripId".update.run()
            sql"DELETE FROM history WHERE trip_id = $tripId".update.run()
            sql"DELETE FROM check_events WHERE trip_id = $tripId".update.run()
            if store.isEmpty then sql"DELETE FROM trips WHERE id = $tripId".update.run()
            else if openTrip(listId).isEmpty then sql"UPDATE trips SET done_at = NULL WHERE id = $tripId".update.run()
          Right(listId)
    }

  /** Adds one trip's ranks to the store's running averages, or (forward = false) takes them back
    * out exactly, so Undo of Done shopping leaves the store as it was.
    */
  private def learn(store: String, ranks: List[(String, Double)], forward: Boolean)(using DbCon): Unit =
    ranks.foreach { (section, rank) =>
      if forward then
        sql"""INSERT INTO store_orders (store, section, avg_rank, samples) VALUES ($store, $section, $rank, 1)
              ON CONFLICT (store, section) DO UPDATE SET
                avg_rank = (store_orders.avg_rank * store_orders.samples + excluded.avg_rank) / (store_orders.samples + 1),
                samples = store_orders.samples + 1""".update.run()
      else
        sql"""UPDATE store_orders SET
                avg_rank = CASE WHEN samples > 1 THEN (avg_rank * samples - $rank) / (samples - 1) ELSE avg_rank END,
                samples = samples - 1
              WHERE store = $store AND section = $section""".update.run()
    }
    if !forward then sql"DELETE FROM store_orders WHERE store = $store AND samples <= 0".update.run(): Unit

  // ---- aisles -----------------------------------------------------------------------------

  /** Locks the item's aisle at `store` (None unlocks it); either way a Skip there is forgotten,
    * so an unlocked item is asked about again. The item's list comes back. Sending it again
    * changes nothing. The store is matched whatever its capitals.
    */
  def setAisle(itemId: String, store: String, aisle: Option[Int]): Task[Either[Problem, String]] =
    db.transact("set-aisle") {
      itemKey(itemId).map { (key, listId) =>
        val at = canonicalStore(store)
        sql"DELETE FROM aisle_skips WHERE store = $at AND key = $key".update.run()
        aisle match
          case Some(n) =>
            sql"INSERT INTO aisle_locks (store, key, aisle) VALUES ($at, $key, $n) ON CONFLICT (store, key) DO UPDATE SET aisle = excluded.aisle".update.run()
          case None =>
            sql"DELETE FROM aisle_locks WHERE store = $at AND key = $key".update.run()
        listId
      }
    }

  /** Skip on the aisle prompt: this item isn't asked about again at this store (an aisle set
    * later from its Sheet still locks). Sending it again changes nothing.
    */
  def skipAisle(itemId: String, store: String): Task[Either[Problem, String]] =
    db.transact("skip-aisle") {
      itemKey(itemId).map { (key, listId) =>
        sql"INSERT INTO aisle_skips (store, key) VALUES (${canonicalStore(store)}, $key) ON CONFLICT DO NOTHING".update.run()
        listId
      }
    }

  private def itemKey(itemId: String)(using DbCon): Either[Problem, (String, String)] =
    sql"SELECT key, list_id FROM items WHERE id = $itemId".query[(String, String)].run().headOption.toRight(Problem.NotFound("item"))

  private def canonicalStore(name: String)(using DbCon): String =
    sql"SELECT name FROM stores WHERE lower(name) = lower($name)".query[String].run().headOption.getOrElse(name)

  // ---- stores and suggestions -------------------------------------------------------------

  def stores: Task[List[String]] =
    db.connect("stores")(sql"SELECT name FROM stores ORDER BY lower(name)".query[String].run().toList)

  /** The stores whose spot is saved ("I'm at this store"), by name. */
  def located: Task[List[String]] =
    db.connect("stores-located")(sql"SELECT name FROM stores WHERE lat IS NOT NULL ORDER BY lower(name)".query[String].run().toList)

  def spots: Task[List[Places.Spot]] =
    db.connect("store-spots") {
      sql"SELECT name, lat, lng, accuracy_m FROM stores WHERE lat IS NOT NULL".query[(String, Double, Double, Double)].run().toList
        .map(Places.Spot(_, _, _, _))
    }

  /** Saves (or replaces) where a store is, adding the store if it's new; its stored spelling. */
  def locate(name: String, lat: Double, lng: Double, accuracy: Double, by: String): Task[String] =
    addStore(name, by).flatMap(saved =>
      db.connect("locate-store") {
        sql"UPDATE stores SET lat = $lat, lng = $lng, accuracy_m = $accuracy, located_at = now() WHERE name = $saved".update.run()
        saved
      }
    )

  /** Forgets where a store is (the store stays). */
  def unlocate(name: String): Task[Unit] =
    db.connect("unlocate-store") {
      sql"UPDATE stores SET lat = NULL, lng = NULL, accuracy_m = NULL, located_at = NULL WHERE lower(name) = lower($name)".update.run()
    }.unit

  /** Adds a store (once, whatever its capitals); the stored spelling comes back. */
  def addStore(name: String, by: String): Task[String] =
    db.connect("add-store") {
      sql"INSERT INTO stores (name, created_by) VALUES ($name, $by) ON CONFLICT DO NOTHING".update.run()
      canonicalStore(name)
    }

  /** Names for one list's add bar to suggest: what's been bought or added most often on that list
    * (never another's: gifts don't come up for groceries), then most recently, one spelling per
    * name (the latest).
    */
  def suggestions(listId: String, limit: Int = 300): Task[List[String]] =
    db.connect("suggestions") {
      sql"""WITH seen AS (
              SELECT key, display_name AS name, bought_at AS at FROM history WHERE list_id = $listId
              UNION ALL SELECT key, name, created_at FROM items WHERE list_id = $listId AND deleted_at IS NULL
            )
            SELECT (array_agg(name ORDER BY at DESC))[1], count(*) AS n, max(at) AS last FROM seen
            GROUP BY key ORDER BY n DESC, last DESC LIMIT $limit""".query[(String, Long, Instant)].run().map(_._1).toList
    }

  // ---- Feasts: a recipe's groceries ----------------------------------------------------------

  /** A recipe's ingredients onto Groceries. Adding the same recipe again replaces its parts, so a
    * double tap is harmless, and a row the recipe already had keeps its id, section and note.
    * Checked items are never touched: a match only merges into an unchecked one.
    */
  def addRecipe(recipeId: String, title: String, entries: List[Entry], by: String): Task[Unit] =
    db.transact("add-recipe") {
      lock(GroceriesId)
      val before = deleteRecipeParts(recipeId)
      entries.filter(_.key.nonEmpty).foreach { e =>
        val partId = java.util.UUID.randomUUID().toString
        val itemId = openItem(GroceriesId, e.key).getOrElse {
          sql"""INSERT INTO items (id, list_id, name, key, section, added_by)
                VALUES ($partId, $GroceriesId, ${e.name}, ${e.key}, ${sectionFor(e.key)}, $by)""".update.run()
          partId
        }
        insertPart(partId, itemId, "recipe", Some(by), Some(recipeId), Some(title), e)
      }
      // Rows the recipe had before and no longer needs go, unless something else is on them.
      dropEmpty(before)
      ()
    }

  /** Takes one recipe's amounts off Groceries; an unchecked row left with nothing goes too. Kept
    * for Undo: the removal's id, or None when the recipe had nothing (still open) on the list.
    */
  def removeRecipe(recipeId: String, givenId: Option[String] = None): Task[Option[String]] =
    db.transact("remove-recipe") {
      lock(GroceriesId)
      val removal = givenId.getOrElse(java.util.UUID.randomUUID().toString)
      // Sent again (the phone's Outbox replaying it): already done.
      if sql"SELECT 1 FROM removals WHERE id = $removal".query[Int].run().nonEmpty then Some(removal)
      else
        sql"INSERT INTO removals (id, recipe_id) VALUES ($removal, $recipeId)".update.run()
        val kept =
          sql"""INSERT INTO removed_parts (removal_id, $PartColumns)
                SELECT $removal, $PartColumnsOfP FROM parts p JOIN items i ON i.id = p.item_id
                WHERE p.recipe_id = $recipeId AND $OpenItem""".update.run()
        if kept == 0 then
          sql"DELETE FROM removals WHERE id = $removal".update.run()
          None
        else
          val gone = dropEmpty(deleteRecipeParts(recipeId))
          gone.foreach(id => sql"INSERT INTO removed_items (removal_id, item_id) VALUES ($removal, $id)".update.run())
          Some(removal)
    }

  /** Undo for [[removeRecipe]]: the recipe's amounts as they were before it, and its rows back.
    * Whatever the recipe has on the list now is replaced, as re-adding would.
    */
  def restore(removalId: String): Task[Either[Problem, String]] =
    db.transact("restore-recipe") {
      lock(GroceriesId)
      sql"SELECT recipe_id FROM removals WHERE id = $removalId AND undone_at IS NULL FOR UPDATE".query[String].run().headOption match
        case None => Left(Problem.NotFound("removal"))
        case Some(recipeId) =>
          val now = deleteRecipeParts(recipeId)
          sql"""UPDATE items SET deleted_at = NULL
                WHERE bought_trip IS NULL AND id IN (SELECT item_id FROM removed_items WHERE removal_id = $removalId)""".update.run()
          sql"""INSERT INTO parts ($PartColumns) SELECT $PartColumns FROM removed_parts WHERE removal_id = $removalId
                ON CONFLICT (id) DO NOTHING""".update.run()
          dropEmpty(now)
          sql"UPDATE removals SET undone_at = now() WHERE id = $removalId".update.run()
          Right(recipeId)
    }

  /** Deletes the recipe's parts on open (unchecked, not bought or removed) rows; the rows touched. */
  private def deleteRecipeParts(recipeId: String)(using DbCon): List[String] =
    sql"DELETE FROM parts p USING items i WHERE p.item_id = i.id AND p.recipe_id = $recipeId AND $OpenItem RETURNING i.id"
      .returning[String].run().toList.distinct

  /** Of these rows, the ones with no parts left are removed; those ids. */
  private def dropEmpty(itemIds: List[String])(using DbCon): List[String] =
    itemIds.filter(id =>
      sql"""UPDATE items SET deleted_at = now()
            WHERE id = $id AND deleted_at IS NULL AND NOT EXISTS (SELECT 1 FROM parts WHERE item_id = $id)""".update.run() == 1
    )

  /** How many open Groceries items have this recipe's amounts in them. */
  def recipeStatus(recipeId: String): Task[Int] =
    db.connect("recipe-status") {
      sql"""SELECT count(DISTINCT i.id) FROM parts p JOIN items i ON i.id = p.item_id
            WHERE p.recipe_id = $recipeId AND i.list_id = $GroceriesId AND i.deleted_at IS NULL AND i.bought_trip IS NULL"""
        .query[Long].run().head.toInt
    }

object ListStore:
  /** The store's rows, each in the order of the columns read next to it. */
  private[list] object Rows:
    /** The open count and a preview: the first few still to get, in the order they were added. */
    val SummaryColumns = SqlLiteral(
      """SELECT l.id, l.name, l.kind, l.archived,
           (SELECT count(*) FROM items i WHERE i.list_id = l.id AND i.deleted_at IS NULL AND i.bought_trip IS NULL AND NOT i.checked),
           (SELECT string_agg(x.name, ', ' ORDER BY x.created_at, x.id) FROM (
              SELECT i.name, i.created_at, i.id FROM items i
              WHERE i.list_id = l.id AND i.deleted_at IS NULL AND i.bought_trip IS NULL AND NOT i.checked
              ORDER BY i.created_at, i.id LIMIT 4) x)"""
    )

    final case class SummaryRow(id: String, name: String, kind: String, archived: Boolean, open: Long, preview: Option[String]) derives DbCodec:
      def summary: ListSummary = ListSummary(id, name, kind == Kind.Groceries, archived, open.toInt, kind, preview.getOrElse(""))

    val ItemColumns = SqlLiteral("id, name, key, section, note, added_by, checked, created_at, grp, checked_at")

    final case class ItemRow(
      id: String, name: String, key: String, section: String, note: String, addedBy: String, checked: Boolean,
      created: Instant, group: String, checkedAt: Option[Instant],
    ) derives DbCodec

    val PartViewColumns = SqlLiteral("p.item_id, p.source, p.added_by, p.recipe_id, p.recipe_title, p.amount, p.unit")

    final case class PartRow(
      itemId: String, source: String, addedBy: Option[String], recipeId: Option[String], recipeTitle: Option[String],
      amount: Option[Double], unit: Option[String],
    ) derives DbCodec

    /** `id, store, started_by, started_at` of `trips`. */
    final case class TripRow(id: String, store: Option[String], startedBy: String, startedAt: Instant) derives DbCodec:
      def trip: Trip = Trip(id, store, EmailAddress.firstName(startedBy), startedAt.toString)

    val Items = SqlLiteral("items")
    val Parts = SqlLiteral("parts")

    val DeletedNow = SqlLiteral("COALESCE(deleted_at, now())")
    val DeletedNot = SqlLiteral("NULL")

    private val partColumns = "id, item_id, source, added_by, recipe_id, recipe_title, amount, unit, added_at"
    val PartColumns    = SqlLiteral(partColumns)
    val PartColumnsOfP = SqlLiteral(partColumns.split(", ").map("p." + _).mkString(", "))
    val OpenItem       = SqlLiteral("NOT i.checked AND i.deleted_at IS NULL AND i.bought_trip IS NULL")

  /** A typed piece as a list of `kind` keeps it: who it's for (gift lists; `lastFor` when no
    * "Name:" is given) and the entry. Store lists read amounts ("2 cups flour"); the others keep
    * the text as typed ("Call the vet at 3" stays whole).
    */
  def read(kind: String, text: String, lastFor: String = ""): (String, Entry) =
    val clean = text.squished
    def plain(t: String) = Entry(t, Entry.key(t), None, None)
    kind match
      case k if Kind.storeLike(k) => ("", Entry.parse(clean))
      case Kind.Gifts =>
        forWhom(clean) match
          case Some((who, what)) => (who, plain(what))
          case None              => (lastFor, plain(clean))
      case _ => ("", plain(clean))
