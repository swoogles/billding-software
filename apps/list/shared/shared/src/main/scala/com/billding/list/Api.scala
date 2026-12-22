package com.billding.list

import com.billding.platform.text.*
import zio.json.*

/** What List's server and page say to each other. The server does the thinking (parsing, adding
  * up, sections, order, display text); the page draws a [[ListView]] as it comes.
  *
  * Ids for new things (pieces, lists, trips) are made on the phone, so sending one twice does
  * nothing extra: a write can be replayed safely (the Outbox will rely on it).
  */
object Api:
  /** The fixed sections, in the order a store walk usually goes. */
  val Sections: List[String] = List(
    "Produce", "Bakery", "Meat & Seafood", "Dairy & Eggs", "Frozen", "Pantry", "Snacks", "Beverages",
    "Household", "Personal care", "Other",
  )

  /** The Groceries list's id: always there, never renamed, archived or deleted. */
  val GroceriesId = "groceries"

  val MaxText   = 200
  val MaxPieces = 100

  /** Each list's own look. Groceries is the fixed list; shopping lists are drawn the same way
    * (sections in store order, aisles, trips); packing is a flat checklist that's unchecked all at
    * once for the next trip; gifts are grouped by person ("Ana: scarf"); to-dos fold checked ones
    * away under "Done".
    */
  object Kind:
    val Groceries = "groceries"
    val Shopping  = "shopping"
    val Packing   = "packing"
    val Gifts     = "gifts"
    val Todo      = "todo"

    /** The kinds a new list can be, in the order they're offered, with their names. */
    val choices: List[(String, String)] = List(Shopping -> "Shopping", Packing -> "Packing", Gifts -> "Gifts", Todo -> "To-do")

    def name(kind: String): String = if kind == Groceries then "Groceries" else choices.find(_._1 == kind).fold("Shopping")(_._2)

    /** Drawn like Groceries: sections, store order, aisles and trips. */
    def storeLike(kind: String): Boolean = kind == Groceries || kind == Shopping

  /** A list as the overview shows it. `open` counts what's still to get; `preview` is a few of
    * those, already joined ("milk, eggs, bread").
    */
  final case class ListSummary(
    id: String,
    name: String,
    groceries: Boolean,
    archived: Boolean,
    open: Int,
    kind: String = Kind.Shopping,
    preview: String = "",
  ) derives JsonCodec

  /** Who a gift is for, when there's no "Name:" in front of it. */
  val Anyone = "Anyone"

  /** "Ana: scarf" is the gift "scarf" for Ana; anything else has no person. */
  def forWhom(text: String): Option[(String, String)] =
    val i = text.indexOf(':')
    if i <= 0 || i > 40 then None
    else
      val (who, what) = (text.take(i).trim, text.drop(i + 1).trim)
      Option.when(who.nonEmpty && what.nonEmpty && !what.startsWith("//"))((who.head.toUpper +: who.tail, what))

  /** A recipe (from Feasts) with amounts on a row, so the row's Sheet can offer to remove them. */
  final case class RecipeRef(id: String, title: String) derives JsonCodec

  /** One row, ready to draw: `detail` is "3 cups · Lasagna · Ana", already joined. `aisle` is
    * the aisle locked for it at the view's store; `askAisle` says to ask for one when it's
    * checked off (a trip at a store, nothing locked or skipped there): the page asks
    * only when the server says so.
    */
  final case class Row(
    id: String,
    name: String,
    amountText: String,
    detail: String,
    sources: List[String],
    addedBy: String,
    note: String,
    section: String,
    checked: Boolean,
    recipes: List[RecipeRef] = Nil,
    aisle: Option[Int] = None,
    askAisle: Boolean = false,
  ) derives JsonCodec

  final case class SectionView(name: String, rows: List[Row]) derives JsonCodec

  final case class Trip(id: String, store: Option[String], startedBy: String, startedAt: String) derives JsonCodec

  /** A whole list, groups in order, rows in order. `checked` counts the ticked rows. `store` is
    * the store the order (and the rows' aisles) are for: the open trip's, else the list's last.
    * During a trip at a store, rows with a locked aisle come under "Aisle 3" groups.
    */
  final case class ListView(list: ListSummary, sections: List[SectionView], trip: Option[Trip], checked: Int, store: Option[String] = None) derives JsonCodec

  /** One piece of what was typed ("2 cups flour"), with an id made on the phone. */
  final case class Piece(id: String, text: String) derives JsonCodec
  final case class AddItems(pieces: List[Piece]) derives JsonCodec

  /** What was typed or shared, cut into pieces: commas and new lines part them, and a leading
    * bullet, dash, checkbox ("▢", "[ ]", "- [x]") or list number ("1.") goes, as notes and recipe
    * pages put them in front of each line. Empty pieces and bare links are dropped.
    */
  def split(text: String): List[String] =
    text.split("[,\n\r]").toList.map(clean).filter(p => p.nonEmpty && !p.matches("(?i)https?://\\S*"))

  private val Marker = "^(?:[-*+•·◦▪▫‣⁃–—○●□■▢☐☑☒✓✔✗✘]+\\s*|\\[[ xX✓]?\\]\\s*|\\d{1,2}[.)]\\s+)"

  private def clean(piece: String): String =
    val once = piece.squished.replaceFirst(Marker, "").trim
    if once == piece.trim then once else clean(once) // "- [ ] eggs": dash, then box

  /** What the add bar offers while someone types: names from `known` (this list's own, best first)
    * that go on from the last piece typed. A name starting with what's typed comes before one with
    * a later word that does ("chips" finds "tortilla chips"). An amount or a person in front is
    * kept: "2 cups fl" offers flour, "Ana: sc" a scarf.
    */
  def suggest(typed: String, known: List[String], limit: Int = 8): List[Suggestion] =
    val cut             = typed.lastIndexWhere(c => c == ',' || c == '\n' || c == '\r') + 1
    val (before, piece) = (typed.take(cut), typed.drop(cut).dropWhile(_.isWhitespace))
    val colon           = piece.indexOf(':') + 1
    val afterPerson     = piece.drop(colon).dropWhile(_.isWhitespace)
    // Where the name may start: at once, or (after a number) at any later word.
    val starts =
      if afterPerson.headOption.exists(c => c.isDigit || "¼½¾⅓⅔⅛".contains(c)) then
        afterPerson.tails.toList.init.filter(t => t.length == afterPerson.length || afterPerson(afterPerson.length - t.length - 1).isWhitespace)
      else List(afterPerson)
    starts.iterator
      .map { start =>
        val want = start.squished.toLowerCase
        val (first, later) = known
          .filter(n => want.nonEmpty && n.toLowerCase != want && s" ${n.toLowerCase}".contains(s" $want"))
          .partition(_.toLowerCase.startsWith(want))
        (first ++ later).take(limit).map(n => Suggestion(n, split(before) :+ (piece.dropRight(start.length) + n)))
      }
      .find(_.nonEmpty)
      .getOrElse(Nil)

  /** One name to offer, and every piece to add when it's picked (what was typed before it too). */
  final case class Suggestion(name: String, pieces: List[String])

  /** Shared text to read without adding anything: the pieces as [[split]] cut them. */
  final case class ParseRequest(pieces: List[String]) derives JsonCodec

  /** One piece as it would be added: `name` and `amount` ("2 cups") as the row would show them,
    * and the section it would go under on Groceries (someone's earlier pick, else a guess).
    */
  final case class Parsed(text: String, name: String, amount: String, section: String) derives JsonCodec

  /** Only the fields given change. A new section is remembered for the item's name. */
  final case class ItemEdit(name: Option[String] = None, note: Option[String] = None, section: Option[String] = None) derives JsonCodec

  final case class NewList(id: String, name: String, kind: String = Kind.Shopping) derives JsonCodec
  final case class Rename(name: String) derives JsonCodec
  final case class SetKind(kind: String) derives JsonCodec

  /** Uncheck all (a packing list, for the next trip): the rows it unchecked, so Undo can check
    * them again, and the list as it now is.
    */
  final case class Unchecked(ids: List[String], view: ListView) derives JsonCodec
  final case class ItemIds(ids: List[String]) derives JsonCodec

  /** Each person's settings (platform/db UserDocs at /api/me, kept on the phone too).
    * `allLists` false is grocery mode: the app opens straight to Groceries. `keepAwake` keeps
    * the screen on while a trip is open (Screen Wake Lock, where the browser has it).
    */
  final case class Prefs(allLists: Boolean = false, keepAwake: Boolean = true) derives JsonCodec

  final case class StartTrip(id: String, store: String) derives JsonCodec

  /** The "someone's shopping" heads-up for me: whether the server can send it at all, and whether
    * I get it (I have a push subscription). GET/PUT/DELETE /api/push.
    */
  final case class HeadsUpSetting(available: Boolean, on: Boolean) derives JsonCodec
  /** Turning it on: this browser's push endpoint (platform/client `Push.subscribe`). */
  final case class PushEndpoint(endpoint: String) derives JsonCodec

  /** My Shortcut key for Siri (GET/DELETE /api/shortcut-key): whether I have one, and when it
    * was made (ISO-8601). The key itself is only ever in [[NewShortcutKey]].
    */
  final case class ShortcutKeyStatus(on: Boolean, made: Option[String] = None) derives JsonCodec
  /** A key just made (POST /api/shortcut-key), shown once; it replaces any older one. */
  final case class NewShortcutKey(key: String) derives JsonCodec
  /** Where a Shortcut sends what it heard: POST with `Authorization: Bearer <key>`. */
  val ShortcutPath = "/shortcut/add"

  /** Locks an item's aisle at a store (None unlocks it). Sending it again changes nothing. */
  final case class SetAisle(store: String, aisle: Option[Int]) derives JsonCodec

  /** Skip on the aisle prompt: not asked again for this item at this store. */
  final case class SkipAisle(store: String) derives JsonCodec

  val MaxAisle = 999
  final case class StoreName(name: String) derives JsonCodec

  /** Store awareness (web only): one foreground location reading from the phone, in degrees and
    * metres. Sent to find the nearest saved store (POST /api/stores/nearest), and with a store's
    * name to save where that store is ("I'm at this store", PUT /api/stores/place). The server
    * keeps only stores' spots, never where anyone was.
    */
  final case class Here(lat: Double, lng: Double, accuracy: Double) derives JsonCodec
  final case class StorePlace(store: String, lat: Double, lng: Double, accuracy: Double) derives JsonCodec

  /** The saved store the phone looks to be at, and roughly how far its saved spot is; none when
    * no saved store is within reach.
    */
  final case class NearestStore(store: Option[String], metres: Option[Int] = None) derives JsonCodec

  /** `?shopping=<store name>` (an arrival automation, or the icon's "Start shopping" with `1`):
    * the store it names, if any.
    */
  def shoppingAt(param: Option[String]): Option[String] =
    param.map(_.squished).filter(n => n.nonEmpty && n != "1" && n.length <= 60)

  /** Done shopping, with the trip's id made on the phone (the open trip's, or a new one) so Undo
    * works before the server has answered.
    */
  final case class DoneShopping(tripId: Option[String] = None) derives JsonCodec

  /** What Done shopping did, so the page can offer Undo. */
  final case class Done(tripId: String, count: Int, view: ListView) derives JsonCodec

  /** What removing a recipe's items did: `removal` (for Undo) is None when nothing was there. */
  final case class RecipeRemoved(removal: Option[String], view: ListView) derives JsonCodec

  /** Pushed to open pages: which list changed, and what about it ("items", "trip", "lists",
    * "everything"). The page fetches the list again.
    */
  final case class Changed(list: String, what: String) derives JsonCodec
