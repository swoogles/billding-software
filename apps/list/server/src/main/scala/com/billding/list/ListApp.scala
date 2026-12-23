package com.billding.list

import com.billding.platform.text.*
import com.billding.list.Api.*
import com.billding.platform.db.{UserDocs, database}
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp, LiveUpdates, Refused}
import com.billding.platform.hosting.Requests.*
import com.billding.platform.push.WebPush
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

  // On the root MCP: list_lists, list_get_items, and list_add_items with "Add to family lists".
  override val agentReads = List(
    AppRead.get("lists", "The family's shopping lists: name, whether archived, and how many items are still to get.", "/api/lists"),
  )
  override val agentTools = ListTools.all

  // Siri & Shortcuts: an iOS Shortcut has no cookie of ours, so this one path skips the sign-in
  // gate and checks a Shortcut key itself (ListApi.shortcutAdd). It can only add items.
  override val publicPaths = Set(ShortcutPath)

  val web = WebApp(
    folder          = "list",
    name            = "List",
    shortName       = "List",
    description     = "The family's shopping lists: Groceries from Feasts, everything else by hand",
    themeColor      = "#2f8f5b",
    backgroundColor = "#2f8f5b",
    // Android's share sheet: shared text (a recipe's ingredients, a note) opens /share to pick from.
    acceptsShares   = true,
    // The "someone's shopping" heads-up (HeadsUp): fixed wording, a tap opens Groceries.
    push            = Some(WebApp.PushNotice(HeadsUp.Notice, url = "/", tag = "shopping")),
    // Long-press on the icon (Android): the client reads ?add (focus the add field) and ?shopping (pick a store).
    shortcuts       = List(
      WebApp.Shortcut("Add to Groceries", "/?add=1", shortName = Some("Add")),
      WebApp.Shortcut("Start shopping", "/?shopping=1", shortName = Some("Shop")),
    ),
  )

  val Schema = "list"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    context.database(Schema).flatMap(pool => HeadsUp.start(pool, context).flatMap(buildWith(pool, _, context.hasGrant)))

  /** The page and the API, on these tables, with no heads-up (tests that don't need it). A
    * Shortcut key's owner counts as still granted unless `hasGrant` says otherwise.
    */
  def build(pool: DataSource, hasGrant: String => UIO[Boolean] = _ => ZIO.succeed(true)): Task[Routes[Any, Response]] =
    buildWith(pool, None, hasGrant)

  /** The page and the API, on these tables, with the "someone's shopping" heads-up if there is
    * one. `hasGrant` is asked on every Shortcut add whether the key's owner may still use List.
    */
  def buildWith(pool: DataSource, headsUp: Option[HeadsUp], hasGrant: String => UIO[Boolean]): Task[Routes[Any, Response]] =
    for
      store <- ZIO.succeed(ListStore(pool))
      limit <- ShortcutLimit.make()
      _     <- store.ensureGroceries
      live  <- LiveUpdates.make[String, Changed]
      _     <- Groceries.started(Groceries(store, live))
      // Each person's settings (grocery mode or all lists), at /api/me.
      docs  <- UserDocs.open(pool)
    yield ListApi(store, live, headsUp, Some(ShortcutKeys(pool)), limit, hasGrant).routes ++ UserDocs.routes(docs, Prefs(), stage = "list", maxBytes = 4 * 1024)()

/** What Feasts' server calls in-process (both run in one host) to put a recipe's groceries on the
  * list, take them off again (with Undo), and ask whether they're there. Every change tells open
  * List pages through List's own [[LiveUpdates]], which is why Feasts gets this object from List
  * ([[Groceries.running]]) rather than opening the `list` schema itself: a second pool would come
  * with a second, deaf set of watchers.
  */
final class Groceries(store: ListStore, live: LiveUpdates[String, Changed]):
  private def changed = live.publish(ListApi.key(GroceriesId), Changed(GroceriesId, "items"))

  /** Replaces whatever this recipe had on Groceries with `items`. */
  def addRecipe(recipeId: String, title: String, items: List[Groceries.Item], by: String): Task[Unit] =
    store.addRecipe(recipeId, title, items.map(_.entry), by) *> changed

  /** The removal's id for [[restore]], or None when the recipe had nothing on the list. */
  def removeRecipe(recipeId: String, removalId: Option[String] = None): Task[Option[String]] =
    store.removeRecipe(recipeId, removalId).tap(r => changed.when(r.isDefined))

  /** Undo for [[removeRecipe]]: the recipe's id, or None if that removal isn't one (or was undone). */
  def restore(removalId: String): Task[Option[String]] =
    store.restore(removalId).flatMap {
      case Right(recipeId) => changed.as(Some(recipeId))
      case Left(_)         => ZIO.none
    }

  /** How many Groceries items carry this recipe's amounts (0: none on the list). */
  def recipeStatus(recipeId: String): Task[Int] = store.recipeStatus(recipeId)

  /** What's still to buy, by section in walking order: (section, [(name, amount text)]). For
    * TRMNL's Groceries screen, which reads and never changes the list.
    */
  def toBuy: Task[List[(String, List[(String, String)])]] =
    store.view(GroceriesId, "").map(_.toList.flatMap(_.sections).map(s =>
      s.name -> s.rows.filterNot(_.checked).map(r => r.name -> r.amountText)
    ).filter(_._2.nonEmpty))

object Groceries:
  /** One ingredient as Feasts has it: "yellow onion", 1, None. */
  final case class Item(name: String, amount: Option[Double] = None, unit: Option[String] = None):
    def entry: Entry =
      val clean = name.squished
      Entry(clean, Entry.key(clean), amount, unit)

  private val current = com.billding.platform.hosting.Running[Groceries]()

  /** Called when List's routes start: this is the one Feasts reaches. The newest start wins. */
  private[list] def started(g: Groceries): UIO[Unit] = current.started(g)

  /** List's Groceries. The host starts apps side by side, so right after a deploy Feasts may ask
    * before List is up: it waits up to `patience` for it, then None (List didn't start).
    */
  def running(patience: Duration = 15.seconds): UIO[Option[Groceries]] = current.get(patience)

/** The list API. Every change answers with the list as it now is (so the phone can draw it at
  * once) and tells the other open pages through [[LiveUpdates]].
  */
final class ListApi(
  store: ListStore,
  live: LiveUpdates[String, Changed],
  headsUp: Option[HeadsUp] = None,
  keys: Option[ShortcutKeys] = None,
  limit: ShortcutLimit = ShortcutLimit.fresh(),
  // Asked on every Shortcut add; with none, no Shortcut key works.
  hasGrant: String => UIO[Boolean] = _ => ZIO.succeed(false),
):
  import ListApp.web
  import ListApi.ShortcutBody

  private val groceries = Groceries(store, live)

  private val IdPattern = "[A-Za-z0-9_-]{1,64}"

  private def checkId(id: String, what: String): IO[Refused, String] =
    refuse(Status.BadRequest, s"That $what id isn't one.").unless(id.matches(IdPattern)).as(id)

  private def text(raw: String, what: String, max: Int = MaxText): IO[Refused, String] =
    val t = raw.squished
    if t.isEmpty then refuse(Status.BadRequest, s"Give it a $what.")
    else if t.length > max then refuse(Status.BadRequest, s"Keep the $what under $max characters.")
    else ZIO.succeed(t)

  /** A kind a list can be made as or changed to (not Groceries: there's only one). */
  private def madeKind(kind: String): IO[Refused, String] =
    if Kind.choices.exists(_._1 == kind) then ZIO.succeed(kind) else refuse(Status.BadRequest, "That isn't a kind of list.")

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

  private def headsUpSetting(me: String): Task[HeadsUpSetting] =
    headsUp.fold(ZIO.succeed(HeadsUpSetting(available = false, on = false)))(h => h.subscriptions.has(me).map(HeadsUpSetting(true, _)))

  /** A sentence for Siri to say (or a Shortcut to show), as plain text. */
  private def say(status: Status, sentence: String): Response = Response.text(sentence).status(status)

  /** `POST /shortcut/add` from an iOS Shortcut: outside the sign-in gate (`publicPaths`), so it
    * checks for itself a live Shortcut key (`Authorization: Bearer list_…`) whose owner still may
    * use List, at most 30 adds a minute per key. Anything wrong with the key is a bare 401. The
    * body is JSON `{"text": "...", "list": "Costco"}`, a form (`text=…&list=…`) or plain text (with
    * `?list=` if wanted); the text is read the way [[Spoken]] says. The answer is a sentence:
    * "Added milk and eggs to Groceries."
    */
  private def shortcutAdd(r: Request): UIO[Response] =
    def refused(reason: String, status: Status = Status.Unauthorized, sentence: String = "Unauthorized", who: String = "") =
      (ZIO.logWarning(s"Shortcut add refused: $reason")
        @@ ZIOAspect.annotated("stage" -> "list-shortcut", "app" -> "list", "reason" -> reason, "who" -> who)).as(say(status, sentence))
    val presented = r.headers.get("Authorization").filter(_.regionMatches(true, 0, "Bearer ", 0, 7)).map(_.drop(7).trim)
    (presented match
      case None                                     => refused("no-key")
      case Some(key) if !ShortcutKeys.wellFormed(key) => refused("malformed-key")
      case Some(key) =>
        limit.allow(ShortcutKeys.hash(key)).flatMap {
          case false => refused("rate-limited", Status.TooManyRequests, "That's a lot of adds at once. Try again in a minute.")
          case true =>
            ZIO.foreach(keys)(_.owner(key)).map(_.flatten).flatMap {
              case None => refused("unknown-key")
              case Some(email) =>
                hasGrant(email).flatMap {
                  case false => refused("no-grant", who = email)
                  case true  => addSpoken(r, email)
                }
            }
        }
    ).catchAllCause { cause =>
      cause.failureOption.collect { case Refused(response) => response } match
        case Some(response) => ZIO.succeed(response)
        case None =>
          (ZIO.logErrorCause("Shortcut add failed", cause) @@ ZIOAspect.annotated("stage" -> "list-shortcut", "app" -> "list"))
            .as(say(Status.InternalServerError, "Sorry, I couldn't add that just now. Try again in a bit."))
    }

  private def addSpoken(r: Request, email: String): Task[Response] =
    def no(status: Status, sentence: String) = ZIO.fail(Refused(say(status, sentence)))
    for
      raw    <- r.body.asString
      _      <- no(Status.RequestEntityTooLarge, "That's too much to add at once.").when(raw.length > 8000)
      kind    = r.headers.get(Header.ContentType).map(_.mediaType.fullType).getOrElse("")
      parsed <- ZIO.fromEither(ListApi.readShortcut(kind, raw)).orElse(no(Status.BadRequest, "That request didn't make sense."))
      names   = Spoken.split(parsed.text.getOrElse("")).map(_.replaceAll("\\s+", " ").take(MaxText))
      _      <- no(Status.BadRequest, "I didn't catch anything to add.").when(names.isEmpty)
      _      <- no(Status.BadRequest, s"That's more than $MaxPieces things. Add fewer at once.").when(names.size > MaxPieces)
      wanted  = parsed.list.orElse(r.url.queryParam("list")).flatMap(_.nonBlank)
      open   <- store.lists.map(_.filterNot(_.archived))
      list   <- wanted match
                  case None    => ZIO.fromOption(open.find(_.groceries)).orElse(no(Status.NotFound, "Groceries isn't there."))
                  case Some(n) => ZIO.fromOption(open.find(l => l.name.equalsIgnoreCase(n) || l.id == n))
                                    .orElse(no(Status.NotFound, s"There's no list called $n."))
      batch  <- Random.nextUUID
      pieces  = names.zipWithIndex.map((t, i) => Piece(s"s-$batch-$i", t))
      _      <- store.add(list.id, pieces, email).flatMap(done)
      _      <- tell(list.id, "items")
      _      <- ZIO.logInfo(s"Shortcut added ${names.size} to ${list.name}") @@ ZIOAspect.annotated("stage" -> "list-shortcut", "app" -> "list")
    yield say(Status.Ok, s"Added ${Phrase.and(names)} to ${list.name}.")

  val routes: Routes[Any, Response] = Routes(
    Method.GET / ""                       -> page,
    Method.GET / "siri"                   -> page,
    Method.POST / "shortcut" / "add"      -> handler((r: Request) => shortcutAdd(r)),

    // My Shortcut key: whether I have one, a new one (shown this once, replacing the old), none.
    Method.GET / "api" / "shortcut-key" -> handler((r: Request) => as("list-shortcut-key", r)(me =>
      ZIO.foreach(keys)(_.made(me)).map(_.flatten).map(m => ok(ShortcutKeyStatus(m.isDefined, m.map(_.toString))))
    )),
    Method.POST / "api" / "shortcut-key" -> handler((r: Request) => as("list-shortcut-key-make", r)(me =>
      ZIO.fromOption(keys).orElse(refuse(Status.ServiceUnavailable, "Shortcut keys aren't set up here.")).flatMap(_.make(me)).tap(_ => ZIO.logInfo("Shortcut key made") @@ ZIOAspect.annotated("stage" -> "list-shortcut", "app" -> "list"))
        .map(k => ok(NewShortcutKey(k)))
    )),
    Method.DELETE / "api" / "shortcut-key" -> handler((r: Request) => as("list-shortcut-key-off", r)(me =>
      ZIO.foreachDiscard(keys)(_.revoke(me)).as(ok(ShortcutKeyStatus(on = false)))
    )),
    Method.GET / "lists" / string("id")   -> handler((_: String, _: Request) => web.page),
    Method.GET / "share"                  -> page,

    // What shared text would add, read the way an add reads it, without adding anything.
    Method.POST / "api" / "parse" -> handler((r: Request) => as("list-parse", r) { _ =>
      for
        in     <- body[ParseRequest](r)
        _      <- refuse(Status.BadRequest, s"At most $MaxPieces at once.").when(in.pieces.size > MaxPieces)
        texts  <- ZIO.foreach(in.pieces)(text(_, "name"))
        parsed  = texts.map(t => t -> Entry.parse(t)).filter(_._2.key.nonEmpty)
        sects  <- store.sectionsFor(parsed.map(_._2.key))
      yield ok(parsed.map((t, e) =>
        Parsed(t, e.name, Quantities.total(List(Quantities.Part(e.amount, e.unit))), sects.getOrElse(e.key, SectionGuess.Other))
      ))
    }),

    // Lists
    Method.GET / "api" / "lists" -> handler((r: Request) => as("list-lists", r)(_ => store.lists.map(ok(_)))),
    Method.POST / "api" / "lists" -> handler((r: Request) => as("list-create", r) { me =>
      for
        in   <- body[NewList](r)
        id   <- checkId(in.id, "list")
        name <- text(in.name, "name", 60)
        kind <- madeKind(in.kind)
        _    <- store.createList(id, name, kind)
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
    // A list's look: shopping, packing, gifts or to-do (Groceries stays as it is).
    Method.PUT / "api" / "lists" / string("id") / "kind" -> handler((id: String, r: Request) => as("list-kind", r) { me =>
      for
        in   <- body[SetKind](r)
        kind <- madeKind(in.kind)
        _    <- store.setKind(id, kind).flatMap(done)
        _    <- tell(id, "lists")
        v    <- viewFor(id, me)
      yield v
    }),
    // Uncheck all (a packing list, for the next trip), with the rows it unchecked for Undo.
    Method.POST / "api" / "lists" / string("id") / "uncheck-all" -> handler((id: String, r: Request) => as("list-uncheck-all", r) { me =>
      for
        ids <- store.uncheckAll(id).flatMap(done)
        _   <- tell(id, "items")
        v   <- store.view(id, me).someOrElseZIO(refuse(Status.NotFound, "No such list."))
      yield ok(Unchecked(ids, v))
    }),
    // Undo for Uncheck all: those rows ticked again.
    Method.POST / "api" / "lists" / string("id") / "check-all" -> handler((id: String, r: Request) => as("list-check-all", r) { me =>
      for
        in  <- body[ItemIds](r)
        _   <- refuse(Status.BadRequest, "Too many at once.").when(in.ids.size > 2000)
        ids <- ZIO.foreach(in.ids)(checkId(_, "item"))
        _   <- store.checkAll(id, ids, me).flatMap(done)
        _   <- tell(id, "items")
        v   <- viewFor(id, me)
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
      // The Blood copy of this app (list.family.blood.<domain>) writes the same tables.
      live.watch(ListApi.key(id), Changed(id, "everything"), look = Some(store.look(id)))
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

    // Aisles: lock one at a store (the answer to the aisle prompt, or the item's Sheet), or skip.
    Method.PUT / "api" / "items" / string("id") / "aisle" -> handler((id: String, r: Request) => as("list-set-aisle", r) { me =>
      for
        in     <- body[SetAisle](r)
        name   <- text(in.store, "store name", 60)
        _      <- refuse(Status.BadRequest, s"Aisles go from 1 to $MaxAisle.").when(in.aisle.exists(n => n < 1 || n > MaxAisle))
        listId <- store.setAisle(id, name, in.aisle).flatMap(done)
        _      <- tell(listId, "items")
        v      <- viewFor(listId, me)
      yield v
    }),
    Method.POST / "api" / "items" / string("id") / "skip-aisle" -> handler((id: String, r: Request) => as("list-skip-aisle", r) { me =>
      for
        in     <- body[SkipAisle](r)
        name   <- text(in.store, "store name", 60)
        listId <- store.skipAisle(id, name).flatMap(done)
        v      <- viewFor(listId, me)
      yield v
    }),

    // Trips
    Method.POST / "api" / "lists" / string("id") / "trip" -> handler((id: String, r: Request) => as("list-start-trip", r) { me =>
      for
        in     <- body[StartTrip](r)
        tripId <- checkId(in.id, "trip")
        name   <- text(in.store, "store name", 60)
        saved  <- store.addStore(name, me)
        trip   <- store.startTrip(id, tripId, saved, me).flatMap(done)
        _      <- ZIO.foreachDiscard(headsUp)(_.tripStarted(me, store.claimHeadsUp(trip)))
        _      <- tell(id, "trip")
        v      <- viewFor(id, me)
      yield v
    }),
    Method.POST / "api" / "lists" / string("id") / "done" -> handler((id: String, r: Request) => as("list-done", r) { me =>
      for
        text           <- r.body.asString.orElse(refuse(Status.BadRequest, "That request couldn't be read."))
        chosen         <- if text.isBlank then ZIO.none
                          else ZIO.fromEither(text.fromJson[DoneShopping]).orElse(refuse(Status.BadRequest, "That request didn't make sense."))
                            .flatMap(d => ZIO.foreach(d.tripId)(checkId(_, "trip")))
        result         <- store.done(id, me, chosen).flatMap(done)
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

    // A recipe's items (from Feasts), from an item's Sheet: removed at once, with Undo.
    Method.DELETE / "api" / "recipes" / string("id") -> handler((id: String, r: Request) => as("list-remove-recipe", r) { me =>
      for
        recipe  <- checkId(id, "recipe")
        chosen  <- ZIO.foreach(r.url.queryParam("removal"))(checkId(_, "removal"))
        removal <- groceries.removeRecipe(recipe, chosen)
        v       <- store.view(GroceriesId, me).someOrElseZIO(refuse(Status.NotFound, "No such list."))
      yield ok(RecipeRemoved(removal, v))
    }),
    Method.POST / "api" / "removals" / string("id") / "undo" -> handler((id: String, r: Request) => as("list-undo-recipe", r) { me =>
      for
        removal <- checkId(id, "removal")
        back    <- groceries.restore(removal)
        _       <- refuse(Status.NotFound, "That can't be undone any more.").when(back.isEmpty)
        v       <- viewFor(GroceriesId, me)
      yield v
    }),

    // The "someone's shopping" heads-up, per person: on is a push subscription, off is none.
    Method.GET / "api" / "push" -> handler((r: Request) => as("list-push", r)(me => headsUpSetting(me).map(ok(_)))),
    Method.GET / "api" / "push" / "key" -> handler((r: Request) => as("list-push-key", r)(_ =>
      headsUp.fold(refuse(Status.ServiceUnavailable, "The heads-up isn't set up here."))(h => ZIO.succeed(ok(h.publicKey)))
    )),
    Method.PUT / "api" / "push" -> handler((r: Request) => as("list-push-on", r) { me =>
      for
        h  <- ZIO.fromOption(headsUp).orElse(refuse(Status.ServiceUnavailable, "The heads-up isn't set up here."))
        in <- body[PushEndpoint](r)
        _  <- refuse(Status.BadRequest, "This browser's notifications aren't supported.").unless(WebPush.valid(in.endpoint))
        _  <- h.subscriptions.save(me, in.endpoint)
        s  <- headsUpSetting(me)
      yield ok(s)
    }),
    Method.DELETE / "api" / "push" -> handler((r: Request) => as("list-push-off", r) { me =>
      ZIO.foreachDiscard(headsUp)(_.subscriptions.remove(me)) *> headsUpSetting(me).map(ok(_))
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
    // Store awareness: where stores are (never where people are), and which one a phone is at.
    Method.GET / "api" / "stores" / "located" -> handler((r: Request) => as("list-stores-located", r)(_ => store.located.map(ok(_)))),
    Method.POST / "api" / "stores" / "nearest" -> handler((r: Request) => as("list-store-nearest", r) { _ =>
      for
        in    <- body[Here](r)
        _     <- refuse(Status.BadRequest, "That isn't a place.").unless(Places.valid(in.lat, in.lng, in.accuracy))
        spots <- store.spots
        found  = Places.nearest(spots, in.lat, in.lng, in.accuracy)
      yield ok(NearestStore(found.map(_._1.store), found.map(f => math.round(f._2).toInt)))
    }),
    Method.PUT / "api" / "stores" / "place" -> handler((r: Request) => as("list-store-place", r) { me =>
      for
        in   <- body[StorePlace](r)
        name <- text(in.store, "store name", 60)
        _    <- refuse(Status.BadRequest, "That isn't a place.").unless(Places.valid(in.lat, in.lng, in.accuracy))
        _    <- refuse(Status.BadRequest, s"Your location is too rough to save (±${math.round(in.accuracy)} m). Try again by the door.")
                  .when(in.accuracy > Places.MaxSaveAccuracy)
        _    <- store.locate(name, in.lat, in.lng, in.accuracy, me)
        _    <- ZIO.logInfo("Store location saved") @@ ZIOAspect.annotated("stage" -> "list-store-place", "app" -> "list")
        all  <- store.located
      yield ok(all)
    }),
    // ?name=<store>: forgets where it is (the store stays).
    Method.DELETE / "api" / "stores" / "place" -> handler((r: Request) => as("list-store-unplace", r) { _ =>
      for
        name <- ZIO.fromOption(r.url.queryParam("name")).orElse(refuse(Status.BadRequest, "Which store?"))
        _    <- store.unlocate(name.trim)
        all <- store.located
      yield ok(all)
    }),
    Method.GET / "api" / "lists" / string("id") / "suggestions" -> handler((id: String, r: Request) =>
      as("list-suggestions", r)(_ => store.suggestions(id).map(ok(_)))),
  ) ++ web.routes

object ListApi:
  /** A Shortcut's JSON body: what was said, and which list (Groceries when none). */
  final case class ShortcutBody(text: Option[String], list: Option[String] = None) derives JsonDecoder

  /** A Shortcut's body by its content type: JSON, a form, or plain text (anything else). */
  def readShortcut(contentType: String, raw: String): Either[String, ShortcutBody] =
    if contentType.contains("json") || (contentType.isEmpty && raw.trim.startsWith("{")) then raw.fromJson[ShortcutBody]
    else if contentType.contains("x-www-form-urlencoded") then
      val form = QueryParams.decode(raw)
      Right(ShortcutBody(form.queryParam("text"), form.queryParam("list")))
    else Right(ShortcutBody(Some(raw), None))

  /** The LiveUpdates key for one list's watchers. */
  def key(listId: String): String = s"list:$listId"
