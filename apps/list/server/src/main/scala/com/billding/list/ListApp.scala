package com.billding.list

import com.billding.list.Api.*
import com.billding.platform.db.database
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp, LiveUpdates, Refused}
import com.billding.platform.hosting.Requests.*
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*
import zio.json.*

import javax.sql.DataSource

/** List, at list.family.<domain>: the family's shopping lists, Groceries from Feasts and everything
  * else by hand. One household: whoever holds the grant sees the same lists.
  */
object ListApp extends HostedApp:
  val name      = "list"
  val subdomain = "list.family"
  override val title       = "List"
  override val description = "The family's shopping lists: Groceries from Feasts, everything else by hand"
  // The family only, like Feasts.
  val access    = Access.Members(Set("family"))

  // Read-only for now (list_get_items on the root); milestone 9 adds list_add_items.
  override val agentReads = List(
    AppRead.get("get_items", "What's on Groceries now: sections in store order, each item with its amount, note and who added it.", s"/api/lists/$GroceriesId"),
  )

  val web = WebApp(
    folder          = "list",
    name            = "List",
    shortName       = "List",
    description     = "The family's shopping lists: Groceries from Feasts, everything else by hand",
    themeColor      = "#2f8f5b",
    backgroundColor = "#2f8f5b",
  )

  val Schema = "list"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    context.database(Schema).flatMap(build)

  /** The page and the API, on these tables. */
  def build(pool: DataSource): Task[Routes[Any, Response]] =
    for
      store <- ZIO.succeed(ListStore(pool))
      _     <- store.ensureGroceries
      live  <- LiveUpdates.make[String, Changed]
    yield ListApi(store, live).routes

/** What Feasts' server calls in-process (both run in one host) to put a recipe's groceries on the
  * list, take them off again, and ask whether they're there. Milestone 4 wires Feasts to it.
  */
final class Groceries(store: ListStore, live: LiveUpdates[String, Changed]):
  private def changed = live.publish(ListApi.key(GroceriesId), Changed(GroceriesId, "items"))

  def addRecipe(recipeId: String, title: String, lines: List[String], by: String): Task[Unit] =
    store.addRecipe(recipeId, title, lines, by) *> changed

  def removeRecipe(recipeId: String): Task[Unit] = store.removeRecipe(recipeId) *> changed

  /** How many Groceries items carry this recipe's amounts (0: none on the list). */
  def recipeStatus(recipeId: String): Task[Int] = store.recipeStatus(recipeId)

/** The list API. Every change answers with the list as it now is (so the phone can draw it at
  * once) and tells the other open pages through [[LiveUpdates]].
  */
final class ListApi(store: ListStore, live: LiveUpdates[String, Changed]):
  import ListApp.web

  private val IdPattern = "[A-Za-z0-9_-]{1,64}"

  private def checkId(id: String, what: String): IO[Refused, String] =
    refuse(Status.BadRequest, s"That $what id isn't one.").unless(id.matches(IdPattern)).as(id)

  private def text(raw: String, what: String, max: Int = MaxText): IO[Refused, String] =
    val t = raw.trim.replaceAll("\\s+", " ")
    if t.isEmpty then refuse(Status.BadRequest, s"Give it a $what.")
    else if t.length > max then refuse(Status.BadRequest, s"Keep the $what under $max characters.")
    else ZIO.succeed(t)

  private def done[A](result: Either[Problem, A]): IO[Refused, A] = result match
    case Right(a)                     => ZIO.succeed(a)
    case Left(p @ Problem.NotFound(_)) => refuse(Status.NotFound, p.message)
    case Left(p)                      => refuse(Status.BadRequest, p.message)

  private def tell(listId: String, what: String): UIO[Unit] =
    live.publish(ListApi.key(listId), Changed(listId, what))

  private def viewFor(listId: String, me: String): Task[Response] =
    store.view(listId, me).flatMap(_.fold(refuse(Status.NotFound, "No such list."))(v => ZIO.succeed(ok(v))))

  /** After a change to one item: tell the list's watchers and answer with its view. */
  private def itemChange(itemId: String, me: String, what: String = "items")(change: => Task[Either[Problem, Unit]]): Task[Response] =
    for
      listId <- store.listOf(itemId).someOrElseZIO(refuse(Status.NotFound, "No such item."))
      _      <- change.flatMap(done)
      _      <- tell(listId, what)
      r      <- viewFor(listId, me)
    yield r

  private val page = handler(web.page)

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""                       -> page,
    Method.GET / "lists" / string("id")   -> handler((_: String, _: Request) => web.page),

    // Lists
    Method.GET / "api" / "lists" -> handler((r: Request) => as("list-lists", r)(_ => store.lists.map(ok(_)))),
    Method.POST / "api" / "lists" -> handler((r: Request) => as("list-create", r) { me =>
      for
        in   <- body[NewList](r)
        id   <- checkId(in.id, "list")
        name <- text(in.name, "name", 60)
        _    <- store.createList(id, name)
        _    <- tell(id, "lists")
        v    <- viewFor(id, me)
      yield v
    }),
    Method.PUT / "api" / "lists" / string("id") -> handler((id: String, r: Request) => as("list-rename", r) { me =>
      for
        in   <- body[Rename](r)
        name <- text(in.name, "name", 60)
        _    <- store.rename(id, name).flatMap(done)
        _    <- tell(id, "lists")
        v    <- viewFor(id, me)
      yield v
    }),
    Method.POST / "api" / "lists" / string("id") / "archive" -> handler((id: String, r: Request) => as("list-archive", r) { me =>
      store.setArchived(id, true).flatMap(done) *> tell(id, "lists") *> viewFor(id, me)
    }),
    Method.POST / "api" / "lists" / string("id") / "unarchive" -> handler((id: String, r: Request) => as("list-unarchive", r) { me =>
      store.setArchived(id, false).flatMap(done) *> tell(id, "lists") *> viewFor(id, me)
    }),
    // A list "goes away" by archiving, so Undo can bring it back; Groceries is refused.
    Method.DELETE / "api" / "lists" / string("id") -> handler((id: String, r: Request) => as("list-delete", r) { me =>
      store.setArchived(id, true).flatMap(done) *> tell(id, "lists") *> viewFor(id, me)
    }),
    Method.GET / "api" / "lists" / string("id") -> handler((id: String, r: Request) => as("list-view", r)(me => viewFor(id, me))),
    Method.GET / "api" / "lists" / string("id") / "live" -> handler((id: String, r: Request) => as("list-live", r)(_ =>
      live.watch(ListApi.key(id), Changed(id, "everything"))
    )),

    // Items
    Method.POST / "api" / "lists" / string("id") / "items" -> handler((id: String, r: Request) => as("list-add", r) { me =>
      for
        in     <- body[AddItems](r)
        _      <- refuse(Status.BadRequest, s"At most $MaxPieces at once.").when(in.pieces.size > MaxPieces)
        pieces <- ZIO.foreach(in.pieces)(p => checkId(p.id, "item").zipWith(text(p.text, "name"))(Piece(_, _)))
        _      <- store.add(id, pieces, me).flatMap(done)
        _      <- tell(id, "items")
        v      <- viewFor(id, me)
      yield v
    }),
    Method.PUT / "api" / "items" / string("id") -> handler((id: String, r: Request) => as("list-edit", r) { me =>
      for
        in      <- body[ItemEdit](r)
        name    <- ZIO.foreach(in.name)(text(_, "name"))
        note    <- ZIO.foreach(in.note)(n => if n.length > 500 then refuse(Status.BadRequest, "Keep the note under 500 characters.") else ZIO.succeed(n.trim))
        section <- ZIO.foreach(in.section)(s => if SectionGuess.isSection(s) then ZIO.succeed(s) else refuse(Status.BadRequest, "That isn't a section."))
        v       <- itemChange(id, me)(store.edit(id, ItemEdit(name, note, section)))
      yield v
    }),
    Method.POST / "api" / "items" / string("id") / "check" -> handler((id: String, r: Request) => as("list-check", r) { me =>
      itemChange(id, me)(store.setChecked(id, true, me))
    }),
    Method.POST / "api" / "items" / string("id") / "uncheck" -> handler((id: String, r: Request) => as("list-uncheck", r) { me =>
      itemChange(id, me)(store.setChecked(id, false, me))
    }),
    Method.DELETE / "api" / "items" / string("id") -> handler((id: String, r: Request) => as("list-delete-item", r) { me =>
      itemChange(id, me)(store.setDeleted(id, true))
    }),
    Method.POST / "api" / "items" / string("id") / "restore" -> handler((id: String, r: Request) => as("list-restore", r) { me =>
      itemChange(id, me)(store.setDeleted(id, false))
    }),

    // Trips
    Method.POST / "api" / "lists" / string("id") / "trip" -> handler((id: String, r: Request) => as("list-start-trip", r) { me =>
      for
        in     <- body[StartTrip](r)
        tripId <- checkId(in.id, "trip")
        name   <- text(in.store, "store name", 60)
        saved  <- store.addStore(name, me)
        _      <- store.startTrip(id, tripId, saved, me).flatMap(done)
        _      <- tell(id, "trip")
        v      <- viewFor(id, me)
      yield v
    }),
    Method.POST / "api" / "lists" / string("id") / "done" -> handler((id: String, r: Request) => as("list-done", r) { me =>
      for
        result         <- store.done(id, me).flatMap(done)
        (tripId, count) = result
        _              <- tell(id, "items")
        _              <- ZIO.logInfo(s"Done shopping: $count items") @@ ZIOAspect.annotated("stage", "list-done")
        v              <- store.view(id, me).someOrElseZIO(refuse(Status.NotFound, "No such list."))
      yield ok(Done(tripId, count, v))
    }),
    Method.POST / "api" / "trips" / string("id") / "undo" -> handler((id: String, r: Request) => as("list-undo-done", r) { me =>
      for
        listId <- store.undoDone(id).flatMap(done)
        _      <- tell(listId, "items")
        v      <- viewFor(listId, me)
      yield v
    }),

    // Stores and suggestions
    Method.GET / "api" / "stores" -> handler((r: Request) => as("list-stores", r)(_ => store.stores.map(ok(_)))),
    Method.POST / "api" / "stores" -> handler((r: Request) => as("list-add-store", r) { me =>
      for
        in   <- body[StoreName](r)
        name <- text(in.name, "store name", 60)
        _    <- store.addStore(name, me)
        all  <- store.stores
      yield ok(all)
    }),
    Method.GET / "api" / "suggestions" -> handler((r: Request) => as("list-suggestions", r)(_ => store.suggestions().map(ok(_)))),
  ) ++ web.routes

object ListApi:
  /** The LiveUpdates key for one list's watchers. */
  def key(listId: String): String = s"list:$listId"
