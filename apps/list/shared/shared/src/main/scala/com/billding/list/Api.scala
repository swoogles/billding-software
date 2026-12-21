package com.billding.list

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

  /** A list as the picker shows it. `open` counts what's still to get. */
  final case class ListSummary(id: String, name: String, groceries: Boolean, archived: Boolean, open: Int) derives JsonCodec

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

  /** Only the fields given change. A new section is remembered for the item's name. */
  final case class ItemEdit(name: Option[String] = None, note: Option[String] = None, section: Option[String] = None) derives JsonCodec

  final case class NewList(id: String, name: String) derives JsonCodec
  final case class Rename(name: String) derives JsonCodec

  final case class StartTrip(id: String, store: String) derives JsonCodec

  /** Locks an item's aisle at a store (None unlocks it). Sending it again changes nothing. */
  final case class SetAisle(store: String, aisle: Option[Int]) derives JsonCodec

  /** Skip on the aisle prompt: not asked again for this item at this store. */
  final case class SkipAisle(store: String) derives JsonCodec

  val MaxAisle = 999
  final case class StoreName(name: String) derives JsonCodec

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
