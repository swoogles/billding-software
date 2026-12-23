package com.billding.list

import com.billding.platform.text.*
import com.billding.list.Api.*
import com.billding.platform.client.{AppBar, Ask, BackOnScreen, Burst, Button, Cached, Card, Checklist, CopyText, Dialog, EditInPlace, Field, FootBar, Geolocation, Http, LiveUpdates, Menu, NewId, Outbox, Pill, Pop, Push, Pwa, Router, Settings, Share, Sheet, Text, Toast, Toggle, Undo, UserDoc, WakeLock}
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.collection.mutable
import scala.concurrent.ExecutionContext.Implicits.global

/** List's page. In grocery mode (the default) it opens straight on Groceries; with "Show all my
  * lists" on (each person's setting) it opens on an overview of every list. It draws whatever the
  * server sends (groups, rows, amounts and detail lines are all the server's, in each list's own
  * look); the page only sends what was typed or tapped.
  */
object Main:
  // ---- where we are ------------------------------------------------------------------------

  /** `/` is Groceries in grocery mode and the overview otherwise; `/lists/<id>` is one list. */
  private enum Page:
    case Home
    case Open(id: String)
    case Siri

  private val router = Router[Page](
    () => Router.segments() match
      case List("lists", id) => Page.Open(id)
      case List("siri")      => Page.Siri
      case _                 => Page.Home,
    {
      case Page.Home     => "/"
      case Page.Open(id) => s"/lists/${Router.encode(id)}"
      case Page.Siri     => "/siri"
    },
    (_, to) => opened(to),
  )

  /** Each person's settings, on this phone too so the right screen shows at once. */
  private val prefs = UserDoc[Prefs]("list.prefs", Prefs())
  private val allLists: Signal[Boolean] = prefs.signal.map(_.getOrElse(Prefs()).allLists).distinct
  private val keepAwake: Signal[Boolean] = prefs.signal.map(_.getOrElse(Prefs()).keepAwake).distinct

  /** The page a list opens at: Groceries is `/` in grocery mode. */
  private def pageOf(listId: String): Page =
    if listId == GroceriesId && !prefs.now().allLists then Page.Home else Page.Open(listId)

  /** Set when a list was opened from inside the app, so its back arrow can simply go back. */
  private var openedHere = false

  private def openList(listId: String): Unit =
    openedHere = true
    router.go(pageOf(listId))

  private def goHome(): Unit =
    if openedHere then { openedHere = false; dom.window.history.back() }
    else router.go(Page.Home, replace = true)

  private val failed = Var(Option.empty[String])

  private val lists       = Cached[List[ListSummary]]("list.lists", "/api/lists", "Could not load your lists.")
  private val stores      = Cached[List[String]]("list.stores", "/api/stores")
  /** The stores whose spot is saved, for "I'm at this store" and the nearest-store pick. */
  private val located     = Cached[List[String]]("list.located", "/api/stores/located")

  /** Every write waits here until the server has it: with no signal it's drawn at once and sent
    * when the signal comes back. A write the server refuses is said at the top.
    */
  private val outbox = Outbox("list", rejected = r => failed.set(Some(r.error)))
  outbox.keep(lists, stores, located)

  private val views = mutable.Map.empty[String, Cached[ListView]]
  private def cacheOf(id: String): Cached[ListView] =
    views.getOrElseUpdate(id, {
      val c = Cached[ListView](s"list.view.$id", s"/api/lists/$id", "Could not load this list.")
      outbox.keep(c)
      c.onArrival(tellAdded)
      c.start()
      c
    })

  // What others added in the last few seconds, so adds close together are said together.
  private var added     = Vector.empty[Row]
  private var addedLast = 0.0

  /** "Bill added eggs", with a pop, when something someone else added turns up during a trip: the
    * shopper may be past its aisle already. What was added on this phone was drawn at once, so it's
    * in `before`; what was added while this phone was away is said when it's back.
    */
  private def tellAdded(before: ListView, now: ListView): Unit =
    val fresh = Local.addedDuringTrip(before, now)
    if fresh.nonEmpty then
      val at = scalajs.js.Date.now()
      added = (if at - addedLast < NewsMs then added else Vector.empty) ++ fresh
      addedLast = at
      toast.show(Local.sayAdded(added.toList), NewsMs)
      Burst.pop(Burst.Warm)

  private val NewsMs = 8000

  /** What's been on each list before, for its add bar: a list only ever suggests its own. */
  private val suggestions = mutable.Map.empty[String, Cached[List[String]]]
  private def suggestionsOf(id: String): Cached[List[String]] =
    suggestions.getOrElseUpdate(id, {
      val c = Cached[List[String]](s"list.suggestions.$id", s"/api/lists/${Router.encode(id)}/suggestions")
      outbox.keep(c)
      c.start()
      c
    })

  private val current = Var(GroceriesId)
  private val view: Signal[Option[ListView]] = current.signal.flatMapSwitch(id => cacheOf(id).signal)
  private val problem: Signal[Option[String]] = current.signal.flatMapSwitch(id => cacheOf(id).problem.signal)

  /** The WebSocket that says when the open list changes, whoever changed it and from where. */
  private val live = Var(Option.empty[LiveUpdates[Changed]])

  private def opened(page: Page): Unit =
    val id = page match
      case Page.Home | Page.Siri => GroceriesId
      case Page.Open(id)         => id
    // The overview's counts and previews: fresh whenever the page changes.
    lists.refresh()
    if current.now() != id || live.now().isEmpty then
      current.set(id)
      live.now().foreach(_.close())
      live.set(Some(LiveUpdates.connect[Changed](s"/api/lists/${Router.encode(id)}/live") { c =>
        cacheOf(id).catchUp()
        if c.what == "lists" || c.what == "everything" then lists.refresh()
      }))


  /** The server's answer to a write (the list as it now is), drawn when nothing else waits. */
  private def drawn(listId: String): String => Unit = text =>
    Http.read[ListView](text).foreach { v => cacheOf(listId).arrive(v); failed.set(None) }

  /** Changes the drawn copy of a list at once, before the server answers (or while offline). */
  private def change(listId: String)(f: ListView => ListView): Unit = cacheOf(listId).update(f)

  private def rowOf(id: String): Option[Row] = cacheOf(current.now()).now().flatMap(_.sections.flatMap(_.rows).find(_.id == id))

  // ---- writes: all through the Outbox, drawn here first ------------------------------------

  private def add(text: String): Unit = addPieces(current.now(), Api.split(text))

  /** The kind of a list, as last drawn (Groceries' look until it's known). */
  private def kindOf(listId: String): String =
    cacheOf(listId).now().map(_.list.kind).orElse(lists.now().flatMap(_.find(_.id == listId).map(_.kind))).getOrElse(Kind.Groceries)

  private def addPieces(listId: String, texts: List[String]): Unit =
    val pieces = texts.map(t => Piece(NewId(), t.take(MaxText)))
    if pieces.nonEmpty then
      outbox.post(s"/api/lists/$listId/items", AddItems(pieces).toJson,
        optimistic = change(listId)(Local.added(pieces, kindOf(listId))),
        reply = text => { drawn(listId)(text); suggestionsOf(listId).refresh() },
      )

  private def setChecked(listId: String, id: String, on: Boolean): Unit =
    outbox.post(s"/api/items/$id/${if on then "check" else "uncheck"}",
      optimistic = change(listId)(Local.checked(id, on)), reply = drawn(listId))

  /** A check-off replaces any aisle question still showing, with a new one when the server says
    * this row needs one (a trip at a store, nothing locked or skipped there).
    */
  private def toggle(id: String): Unit =
    val listId = current.now()
    rowOf(id).foreach { row =>
      val checking = !row.checked
      setChecked(listId, id, checking)
      if checking then
        Undo.offer(s"${row.name} checked off")(setChecked(listId, id, false))
        val trip = cacheOf(listId).now().flatMap(_.trip)
        (trip, trip.flatMap(_.store)) match
          case (Some(_), Some(store)) if row.askAisle =>
            Ask(s"What aisle is ${row.name} on?", label = "Aisle", numeric = true, valid = a => aisleNumber(a).isDefined)(
              answer = a => setAisle(listId, id, store, aisleNumber(a)),
              onSkip = () => skipAisle(listId, id, store),
            )
          case _ => Ask.dismiss()
    }

  private def aisleNumber(text: String): Option[Int] = text.trim.toIntOption.filter(n => n >= 1 && n <= MaxAisle)

  /** Locks (or with None unlocks) the row's aisle at `store`; sending it twice is the same. */
  private def setAisle(listId: String, id: String, store: String, aisle: Option[Int]): Unit =
    outbox.put(s"/api/items/$id/aisle", SetAisle(store, aisle).toJson,
      optimistic = change(listId)(Local.aisle(id, aisle)), reply = drawn(listId))

  private def skipAisle(listId: String, id: String, store: String): Unit =
    outbox.post(s"/api/items/$id/skip-aisle", SkipAisle(store).toJson,
      optimistic = change(listId)(Local.skipped(id)), reply = drawn(listId))

  private def remove(id: String): Unit =
    val listId = current.now()
    rowOf(id).foreach { row =>
      outbox.delete(s"/api/items/$id", optimistic = change(listId)(Local.removed(id)), reply = drawn(listId))
      Undo.offer(s"${row.name} removed")(
        outbox.post(s"/api/items/$id/restore", optimistic = change(listId)(Local.put(row)), reply = drawn(listId))
      )
    }

  /** Takes one recipe's amounts off Groceries (a row keeps what else is on it), with Undo. The
    * removal's id is made here, so Undo works before the server has answered.
    */
  private def removeRecipe(recipe: RecipeRef): Unit =
    val removal = NewId()
    val gone    = cacheOf(GroceriesId).now().fold(Nil)(Local.recipeRows(recipe.id))
    outbox.delete(s"/api/recipes/${Router.encode(recipe.id)}?removal=$removal",
      optimistic = change(GroceriesId)(Local.recipeRemoved(recipe.id)),
      reply = text => Http.read[RecipeRemoved](text).foreach { r => cacheOf(GroceriesId).set(r.view); failed.set(None) },
    )
    Undo.offer(s"${recipe.title}'s items removed")(
      outbox.post(s"/api/removals/$removal/undo",
        optimistic = change(GroceriesId)(v => gone.foldLeft(v)((acc, r) => Local.put(r)(acc))), reply = drawn(GroceriesId))
    )

  private def edit(id: String, change: ItemEdit): Unit =
    val listId = current.now()
    outbox.put(s"/api/items/$id", change.toJson, optimistic = this.change(listId)(Local.edited(id, change)), reply = drawn(listId))

  private def startTrip(store: String): Unit =
    val listId = current.now()
    storesOpen.set(false)
    nearby.set(None)
    val trip = Trip(NewId(), Some(store), "", new scalajs.js.Date().toISOString())
    outbox.post(s"/api/lists/$listId/trip", StartTrip(trip.id, store).toJson,
      optimistic = { change(listId)(Local.tripAt(trip)); stores.update(all => if all.contains(store) then all else all :+ store) },
      reply = text => { drawn(listId)(text); stores.refresh() },
    )

  /** Done shopping (or, on a gift or to-do list, clearing what's checked): the trip's id is the
    * open trip's, or one made here, so Undo needs no answer from the server.
    */
  private def doneShopping(): Unit =
    val listId = current.now()
    Ask.dismiss()
    cacheOf(listId).now().foreach { before =>
      val tripId = before.trip.fold(NewId())(_.id)
      val count  = before.checked
      val things = Phrase.count(count, "item")
      outbox.post(s"/api/lists/$listId/done", DoneShopping(Some(tripId)).toJson,
        optimistic = change(listId)(Local.done),
        reply = text => Http.read[Done](text).foreach { d => cacheOf(listId).set(d.view); failed.set(None); suggestionsOf(listId).refresh() },
      )
      Undo.offer(if Kind.storeLike(before.list.kind) then s"$things put away" else s"$things cleared")(
        outbox.post(s"/api/trips/$tripId/undo", optimistic = change(listId)(Local.undone(before)), reply = drawn(listId))
      )
    }

  /** Uncheck all (a packing list, for the next trip), with Undo ticking the same rows again. */
  private def uncheckAll(): Unit =
    val listId = current.now()
    cacheOf(listId).now().foreach { before =>
      val ids   = before.sections.flatMap(_.rows).filter(_.checked).map(_.id)
      val count = ids.size
      outbox.post(s"/api/lists/$listId/uncheck-all",
        optimistic = change(listId)(Local.uncheckedAll),
        reply = text => Http.read[Unchecked](text).foreach { u => cacheOf(listId).set(u.view); failed.set(None) },
      )
      Undo.offer(s"${Phrase.count(count, "item")} unchecked")(
        outbox.post(s"/api/lists/$listId/check-all", ItemIds(ids).toJson,
          optimistic = change(listId)(Local.checkedAgain(ids.toSet)), reply = drawn(listId))
      )
    }

  private def createList(name: String, kind: String): Unit =
    val id      = NewId()
    val summary = ListSummary(id, name, groceries = false, archived = false, open = 0, kind = kind)
    outbox.post("/api/lists", NewList(id, name, kind).toJson,
      optimistic = {
        cacheOf(id).set(ListView(summary, Nil, None, 0))
        lists.update(_ :+ summary)
      },
      reply = text => { drawn(id)(text); lists.refresh() },
    )
    newListOpen.set(false)
    openList(id)

  private def setKind(id: String, kind: String): Unit =
    outbox.put(s"/api/lists/$id/kind", SetKind(kind).toJson,
      optimistic = { change(id)(Local.kind(kind)); lists.update(_.map(l => if l.id == id then l.copy(kind = kind) else l)) },
      reply = text => { drawn(id)(text); lists.refresh() },
    )

  private def renameList(id: String, name: String): Unit =
    outbox.put(s"/api/lists/$id", Rename(name).toJson,
      optimistic = { change(id)(Local.renamed(name)); lists.update(_.map(l => if l.id == id then l.copy(name = name) else l)) },
      reply = text => { drawn(id)(text); lists.refresh() },
    )

  private def setArchived(id: String, on: Boolean): Unit =
    outbox.post(s"/api/lists/$id/${if on then "archive" else "unarchive"}",
      optimistic = { change(id)(Local.archived(on)); lists.update(_.map(l => if l.id == id then l.copy(archived = on) else l)) },
      reply = text => { drawn(id)(text); lists.refresh() },
    )

  // ---- the page ----------------------------------------------------------------------------

  private val draft       = Var("")
  private val editing     = Var(Option.empty[String])
  private val nameDraft   = Var("")
  private val noteDraft   = Var("")
  private val aisleDraft  = Var("")
  private val listOpen    = Var(false)
  private val newListOpen = Var(false)
  private val newListKind = Var(Kind.Todo)
  private val storesOpen  = Var(false)
  private val newList     = Var("")
  private val newStore    = Var("")

  def main(args: Array[String]): Unit =
    Pwa.Offline.register()
    prefs.load()
    lists.start()
    stores.start()
    located.start()
    opened(router.now())
    outbox.start()
    loadHeadsUp()
    loadShortcutKey()
    if Router.segments() == List("share") then startShare()
    showBadge()
    // The Home Screen icon's shortcuts (WebApp.shortcuts): /?add=1 and /?shopping=1, both on Groceries.
    focusAdd = Router.param("add").isDefined
    // `?shopping=1` (the icon's shortcut) or `?shopping=<store>` (an arrival automation): the
    // picker comes up, with the named or nearest store ready to confirm; nothing starts by itself,
    // so an automation firing in the car park doesn't tell the family anything.
    Router.param("shopping").foreach(p => openStores(Api.shoppingAt(Some(p))))
    if focusAdd || Router.param("shopping").isDefined then
      if prefs.now().allLists then router.go(Page.Open(GroceriesId), replace = true)
      else dom.window.history.replaceState(null, "", "/")
    val root = Option(dom.document.getElementById("root")).getOrElse(dom.document.body)
    root.innerHTML = ""
    render(root, page)

  /** Focus the add field once it's drawn (the "Add to Groceries" shortcut). */
  private var focusAdd = false

  /** What's left to get on Groceries, on the Home Screen icon; kept current from whatever changes
    * it (this phone's taps, the server's copy, live updates), and fetched again when the app comes
    * back on screen, since live updates only follow the list that's open.
    */
  private def showBadge(): Unit =
    val groceries = cacheOf(GroceriesId)
    groceries.signal
      .map(_.map(_.sections.flatMap(_.rows).count(!_.checked)))
      .distinct
      .foreach(_.foreach(Pwa.badge))(using unsafeWindowOwner)
    BackOnScreen {
      lists.refresh()
      suggestionsOf(current.now()).refresh()
      cacheOf(current.now()).catchUp()
      if current.now() != GroceriesId then groceries.refresh()
    }

  private enum Screen:
    case Sharing, Overview, OneList, Siri

  private lazy val screen: Signal[Screen] =
    sharing.signal.map(_.isDefined).combineWith(router.signal, allLists).map {
      case (true, _, _)              => Screen.Sharing
      case (false, Page.Siri, _)     => Screen.Siri
      case (false, Page.Home, true)  => Screen.Overview
      case _                         => Screen.OneList
    }.distinct

  private def page: HtmlElement =
    div(
      AppBar("List", settings),
      child <-- screen.map {
        case Screen.Sharing  => shareScreen
        case Screen.Overview => overviewScreen
        case Screen.OneList  => listScreen
        case Screen.Siri     => siriScreen
      },
      itemSheet,
      listSheet,
      newListSheet,
      storeSheet,
      shareListSheet,
      toast.view,
    )

  // ---- settings: the "someone's shopping" heads-up ----------------------------------------

  private val headsUp = Var(Option.empty[HeadsUpSetting])

  private def loadHeadsUp(): Unit =
    Http.get[HeadsUpSetting]("/api/push").foreach(_.foreach(s => headsUp.set(Some(s))))

  /** On asks this phone for permission and subscribes; off drops the subscription here and on the server. */
  private def setHeadsUp(on: Boolean): Unit =
    if !on then
      headsUp.update(_.map(_.copy(on = false)))
      Push.unsubscribe()
      Http.delete[HeadsUpSetting]("/api/push").foreach(_.foreach(s => headsUp.set(Some(s))))
    else if !headsUp.now().exists(_.available) then toast.show("Notifications aren't set up here yet.")
    else if !Push.supported then toast.show("This browser can't get notifications. On iPhone, add List to the Home Screen first.")
    else
      headsUp.update(_.map(_.copy(on = true)))
      Push.subscribe("/api/push/key").foreach {
        case Some(endpoint) =>
          Http.put[HeadsUpSetting]("/api/push", PushEndpoint(endpoint).toJson).foreach {
            case Right(s) => headsUp.set(Some(s))
            case Left(e)  => loadHeadsUp(); toast.show(e)
          }
        case None => loadHeadsUp(); toast.show("Notifications weren't allowed on this phone.")
      }

  // ---- Siri & Shortcuts: my Shortcut key, and how to make the Shortcut ----------------------

  private val shortcutKey = Var(Option.empty[ShortcutKeyStatus])
  /** A key just made: shown until the page is left, never fetched again. */
  private val freshKey    = Var(Option.empty[String])

  private def loadShortcutKey(): Unit =
    Http.get[ShortcutKeyStatus]("/api/shortcut-key").foreach(_.foreach(s => shortcutKey.set(Some(s))))

  private def makeShortcutKey(): Unit =
    Http.post[NewShortcutKey]("/api/shortcut-key", "").foreach {
      case Right(k) =>
        freshKey.set(Some(k.key))
        loadShortcutKey()
      case Left(e) => toast.show(e)
    }

  private def turnOffShortcutKey(): Unit =
    Http.delete[ShortcutKeyStatus]("/api/shortcut-key").foreach {
      case Right(s) => freshKey.set(None); shortcutKey.set(Some(s)); toast.show("Shortcut key turned off")
      case Left(e)  => toast.show(e)
    }

  private def shortcutUrl: String = dom.window.location.origin + ShortcutPath

  /** Make a key (or a new one, which stops the old), the new key once with Copy, Turn off key. */
  private def shortcutKeyPanel: HtmlElement =
    div(
      cls := tw"flex flex-col gap-2",
      child.maybe <-- freshKey.signal.map(_.map(key =>
        Card(
          cls := "on shortcut-key",
          p(cls := tw"m-0 font-semibold", "Your Shortcut key"),
          CopyText(key, "Copy key"),
          Text.hint("Copy it now: it won't be shown again. It can only add to your lists. Keep it to yourself."),
        )
      )),
      child <-- shortcutKey.signal.combineWith(freshKey.signal).map {
        case (Some(s), fresh) if s.on =>
          div(
            cls := tw"flex flex-col gap-2",
            Option.when(fresh.isEmpty)(Text.hint(s"Your key is on${s.made.map(m => s" (made ${m.take(10)})").getOrElse("")}. Lost it? Make a new one.")),
            div(
              cls := tw"flex flex-wrap gap-2",
              Button(
                "Make a new key",
                onClick --> (_ => Dialog.confirm("Make a new Shortcut key?", yes = "Make a new key",
                  message = "The old key stops working: paste the new one into your Shortcut.")(makeShortcutKey())),
              ),
              Button.danger(
                "Turn off key",
                onClick --> (_ => Dialog.confirm("Turn off your Shortcut key?", yes = "Turn off", danger = true,
                  message = "Your Shortcut stops adding until you make a new key.")(turnOffShortcutKey())),
              ),
            ),
          )
        case (Some(_), _) => Button.primary("Make a Shortcut key", onClick --> (_ => makeShortcutKey()))
        case (None, _)    => Text.muted("Loading…")
      },
    )

  private def setAllLists(on: Boolean): Unit = prefs.update(_.copy(allLists = on))

  private val settings: Settings = Settings()(
    Settings.section(
      "Lists",
      Settings.toggle(
        "Show all my lists",
        allLists,
        setAllLists,
        hint = "Open to all your lists (packing, gifts, to-dos) instead of straight to Groceries.",
      ),
      prefs.notice.view,
      // In grocery mode the other lists are still a tap away, here.
      child.maybe <-- allLists.combineWith(lists.signal).map { (all, ls) =>
        val others = ls.getOrElse(Nil).filterNot(l => l.groceries || l.archived)
        Option.when(!all && others.nonEmpty)(div(
          cls := tw"mt-2 flex flex-col",
          others.map(l =>
            button(
              typ := "button", cls := "menu-item", cls := tw"justify-between px-0!",
              span(l.name), span(cls := "muted", if l.open > 0 then l.open.toString else ""),
              onClick --> (_ => { settings.close(); openList(l.id) }),
            )
          ),
        ))
      },
    ),
    Settings.section(
      "Shopping",
      Settings.toggle(
        "Keep screen on while shopping",
        keepAwake,
        on => prefs.update(_.copy(keepAwake = on)),
        hint = "While a trip is open, so the list is still there between aisles.",
      ),
      Option.when(!WakeLock.supported)(Text.hint("This browser can't keep the screen on.")),
    ),
    Pop.setting,
    Settings.section(
      "Notifications",
      Settings.toggle(
        "Heads-up when someone starts shopping",
        headsUp.signal.map(_.exists(_.on)),
        setHeadsUp,
        hint = "A notification on this phone when someone taps Start shopping, so you can add what you need.",
      ),
      child.maybe <-- headsUp.signal.map(s =>
        if s.exists(!_.available) then Some(Text.hint("Not set up on this server."))
        else Option.when(!Push.supported)(Text.hint("On iPhone, add List to your Home Screen to turn this on."))
      ),
    ),
    Settings.section(
      "Siri & Shortcuts",
      Text.hint("Say “Hey Siri, add to groceries” on your iPhone, or share text to List from any app."),
      shortcutKeyPanel,
      a(
        href := "/siri", cls := tw"mt-1 inline-block",
        "How to set up the Shortcut ›",
        onClick.preventDefault --> (_ => { settings.close(); openedHere = true; router.go(Page.Siri) }),
      ),
    ),
  )

  /** /siri: making the iOS Shortcut by hand, step by step, with the address and the key at hand. */
  private def siriScreen: HtmlElement =
    def step(title: String, body: Modifier[HtmlElement]*) = li(strong(cls := tw"block", title), body)
    mainTag(
      cls := tw"wrap-anywhere",
      div(
        cls := tw"pt-2",
        backButton("List", "Back to List",
          onClick --> (_ => goHome())),
        h1(cls := "list-title", "Add with Siri"),
      ),
      Text.muted("Make an iPhone Shortcut once, then say “Hey Siri, add to groceries” and tell it what you need: “milk and eggs”. It adds to Groceries as you."),
      h2("1. Your key"),
      Text.hint("The Shortcut signs in with a key of its own. Each person makes their own."),
      shortcutKeyPanel,
      h2("2. Make the Shortcut"),
      ol(
        cls := tw"my-2 grid gap-3 pl-5",
        step("Open the Shortcuts app and tap +."),
        step("Add “Dictate Text”.", Text.hint("Search the actions for it. Leave Stop Listening on After Pause.")),
        step("Add “Get Contents of URL”, and paste this as its URL:", CopyText(shortcutUrl)),
        step("Tap the arrow on that action to see more, then:",
          ul(
            cls := tw"mt-1 grid gap-1 pl-4",
            li("Method: ", strong("POST")),
            li("Headers: add one. Key ", code("Authorization"), ", text ", code("Bearer "), " and then your key (one space after Bearer)."),
            li("Request Body: ", strong("JSON"), ". Add a Text field named ", code("text"), " and set it to Dictated Text (tap the field, then pick it above the keyboard)."),
            li("For another list, add a Text field ", code("list"), " with its name, e.g. Costco. Without it, it's Groceries."),
          ),
        ),
        step("Add “Speak Text”.", Text.hint("It speaks Contents of URL, which is List's answer: “Added milk and eggs to Groceries.” Use “Show Result” instead for a quiet one.")),
        step("Name the Shortcut “Add to groceries”.", Text.hint("Tap the name at the top. Siri runs a Shortcut by its name.")),
      ),
      Text.hint("Say “Hey Siri, add to groceries”, wait for it to listen, then say the items. “and” and pauses split them: “milk, eggs and bread” is three. A few foods with “and” in them stay whole, such as mac and cheese and half and half; type anything else like that in the app."),
      h2("3. From the share sheet"),
      Text.muted("iPhone doesn't let web apps into the share sheet, but the same Shortcut can be there:"),
      ol(
        cls := tw"my-2 grid gap-3 pl-5",
        step("Open the Shortcut, tap ⓘ (or the name, then Details) and turn on “Show in Share Sheet”."),
        step("At the top, set what it receives to Text only, and “If there's no input” to “Ask For Text”."),
        step("Delete “Dictate Text”, and set the text field to Shortcut Input instead."),
      ),
      Text.hint("Now sharing text (a note, part of a recipe) to “Add to groceries” adds it, one item per line, and Siri asks “What do you want to add?” when you say it with nothing shared."),
      h2("Optional: open List when you arrive at a store"),
      Text.muted("Web apps can't notice you arriving on their own (no background location), but an iPhone automation can open List for you. Nothing is sent until you tap Start."),
      ol(
        cls := tw"my-2 grid gap-3 pl-5",
        step("In Shortcuts, tap Automation, then + (New Automation), and pick “Arrive”."),
        step("Choose the store's location, and “Run Immediately” (or “Run After Confirmation”)."),
        step("Add “Open URLs” with this address, the store's name as List knows it at the end:",
          CopyText(s"${dom.window.location.origin}/?shopping=Clark's%20Market")),
      ),
      Text.hint("List opens with that store ready: one tap on Start begins the trip (and the heads-up to the family). In List itself, “📍 I'm at this store” while shopping saves where a store is, so Start shopping picks the nearest one whenever you allow location."),
      h2("Turning it off"),
      Text.hint("“Turn off key” in Settings stops the Shortcut at once. Losing List access stops it too."),
    )

  private def listScreen: HtmlElement =
    div(
      // The screen stays on while a trip is open (Settings: Keep screen on while shopping).
      WakeLock.whileTrue(view.map(_.exists(_.trip.isDefined)).combineWith(keepAwake).map(_ && _).distinct),
      mainTag(
        header,
        outbox.chip(cls := tw"mt-2"),
        child.maybe <-- live.signal.flatMapSwitch(_.fold(Val(false))(_.away)).map(Option.when(_)(
          div(Pill.waiting(role := "status", cls := tw"mt-2", "Reconnecting · others' changes may be missing"))
        )),
        child.maybe <-- failed.signal.map(_.map(e => Text.error(e))),
        // Redrawn only when there's something (or nothing) to show; the list itself updates row by row.
        child <-- view.map(_.isDefined).combineWith(problem).distinct.map {
          case (true, _) => body
          case (false, Some(p)) =>
            div(Text.error(p), Option.when(p.startsWith("Sign in"))(Button.primary("Sign in", onClick --> (_ => Pwa.signIn()))))
          case (false, None) => Text.muted("Loading…")
        },
      ),
      addBar,
    )

  /** The kind of the list on screen, once it's drawn. */
  private lazy val kind: Signal[String] = view.map(_.fold(Kind.Groceries)(_.list.kind)).distinct

  private def backButton(to: String, label: String, mods: Modifier[HtmlElement]*): HtmlElement =
    Button.quiet(cls := tw"-mb-2 text-base! no-underline!", aria.label := label, span(aria.hidden := true, "‹ "), to, mods)

  /** A way back (to Groceries in grocery mode, to the overview otherwise) unless this is home;
    * the list's name; Start shopping (store lists) and the list's own settings (not Groceries).
    */
  private def header: HtmlElement =
    div(
      cls := tw"pt-2",
      child.maybe <-- router.signal.combineWith(allLists).map {
        case (Page.Home, _) => None
        case (_, all)       =>
          Some(backButton(if all then "Lists" else "Groceries", if all then "Back to lists" else "Back to Groceries", onClick --> (_ => goHome())))
      },
      div(
        cls := tw"flex items-center justify-between gap-2",
        h1(cls := "list-title", cls := tw"min-w-0 wrap-anywhere", child.text <-- view.map(_.fold("List")(_.list.name))),
        div(
          cls := tw"flex shrink-0 items-center gap-1",
          child.maybe <-- view.map(_.filter(v => Kind.storeLike(v.list.kind)).map(v =>
            v.trip match
              case Some(t) =>
                button(typ := "button", cls := "chip", cls := tw"shrink-0", aria.pressed := "true", aria.label := "Change store",
                  s"At ${t.store.getOrElse("the store")}", onClick --> (_ => openStores(None)))
              case None    => Button("Start shopping", cls := tw"shrink-0", onClick --> (_ => openStores(None)))
          )),
          child.maybe <-- view.map(_.filterNot(_.list.groceries).map(_.list.name)).distinct.map(_.map(name =>
            button(typ := "button", cls := "bar-icon", cls := tw"text-(--muted)!", aria.label := s"About $name", "⋯",
              onClick --> (_ => listOpen.set(true)))
          )),
        ),
      ),
    )

  /** The rows in the list's own look: swipe right to tick (or untick), left to remove; ticked
    * rows leave their sections for one plain "Done" group at the bottom (folded away on a to-do
    * list; a gift there still says who it's for); the button under them ends a trip, readies a packing list for
    * the next one, or clears what's checked.
    */
  private def body: HtmlElement =
    div(
      child.maybe <-- view.map(_.filter(_.sections.isEmpty).map(v =>
        div(
          cls := tw"mt-8 text-center",
          Text.muted(s"Nothing on ${v.list.name} yet. Add something below."),
          Option.when(v.list.kind == Kind.Gifts)(Text.hint("Type “Ana: scarf” to put a gift under Ana.")),
        )
      )),
      child <-- kind.map(k =>
        Checklist[String](
          groups = view.map(_.fold(Nil)(_.sections.map(s => Checklist.Group(Some(s.name), s.rows.map { r =>
            val who = if k == Kind.Gifts && r.checked && s.name != Anyone then s.name else ""
            Checklist.Row(r.id, r.name, detail = Some(Phrase.dotted(who, r.detail, r.note)).filter(_.nonEmpty), checked = r.checked)
          })))),
          onToggle = toggle,
          onOpen = Some(open),
          openLabel = "Edit",
          ticked = if k == Kind.Todo then Checklist.Ticked.Folded else Checklist.Ticked.AtEnd("Done"),
          foldedLabel = "Done",
          swipeRight = Some(Checklist.Swipe.tick),
          swipeLeft = Some(Checklist.Swipe.remove(remove)),
        )
      ),
      child.maybe <-- view.map(_.filter(_.checked > 0).map(v => (v.list.kind, v.checked))).distinct.map(_.map { (k, n) =>
        div(cls := tw"mt-6 flex justify-center",
          k match
            case Kind.Packing      => Button(s"Uncheck all ($n)", onClick --> (_ => uncheckAll()))
            case k if Kind.storeLike(k) => Button.primary(s"Done shopping ($n)", inContext(b => onClick --> { _ => Burst.finish(b.ref); doneShopping() }))
            case Kind.Todo         => Button.quiet(s"Clear done ($n)", onClick --> (_ => doneShopping()))
            case _                 => Button.quiet(s"Clear checked ($n)", onClick --> (_ => doneShopping())),
        )
      }),
    )

  private def open(id: String): Unit =
    rowOf(id).foreach { r =>
      nameDraft.set(r.name)
      noteDraft.set(r.note)
      aisleDraft.set(r.aisle.fold("")(_.toString))
      editing.set(Some(id))
    }

  /** Names this list has had before that match what's being typed. */
  private lazy val offered: Signal[List[Suggestion]] =
    draft.signal.combineWith(current.signal.flatMapSwitch(id => suggestionsOf(id).signal))
      .map((typed, known) => Api.suggest(typed, known.getOrElse(Nil))).distinct

  /** The matches as a row of chips over the add bar; a tap adds that one (and anything typed
    * before it), and the keyboard stays up for the next.
    */
  private def suggestionChips: Signal[Option[HtmlElement]] =
    offered.map(_.nonEmpty).distinct.map(Option.when(_)(
      div(
        cls := "suggestions", role := "group", aria.label := "On this list before",
        children <-- offered.split(_.name) { (name, _, now) =>
          button(typ := "button", cls := "chip", cls := tw"shrink-0", name,
            onMouseDown.preventDefault --> (_ => ()), // the field keeps focus
            onClick.compose(_.sample(now)) --> { s => addPieces(current.now(), s.pieces); draft.set("") },
          )
        },
      )
    ))

  /** One field at the bottom, in thumb reach: "milk, 2 cups flour" adds two. */
  private def addBar: HtmlElement =
    FootBar.form(
      cls := "add-bar",
      onSubmit.preventDefault --> (_ => { add(draft.now()); draft.set("") }),
      input(
        typ := "text", cls := tw"flex-1 rounded-full! px-4!", aria.label := "Add items",
        placeholder <-- kind.map {
          case Kind.Packing => "Add toothbrush, charger…"
          case Kind.Gifts   => "Add Ana: scarf, Ben: lego…"
          case Kind.Todo    => "Add a to-do…"
          case _            => "Add milk, 2 cups flour…"
        },
        autoComplete := "off", htmlAttr("enterkeyhint", com.raquo.laminar.codecs.StringAsIsCodec) := "done",
        controlled(value <-- draft, onInput.mapToValue --> draft),
        onMountCallback { ctx =>
          if focusAdd then
            focusAdd = false
            val field = ctx.thisNode.ref
            scalajs.js.timers.setTimeout(0)(field.focus())
        },
      ),
      button(typ := "submit", cls := "button primary", "Add"),
      child.maybe <-- suggestionChips,
    )

  private def itemSheet: HtmlElement =
    val row = editing.signal.combineWith(view).map((id, _) => id.flatMap(rowOf))
    Sheet(
      "Item",
      editing.signal.map(_.isDefined),
      () => editing.set(None),
      child.maybe <-- row.map(_.map(_.id)).distinct.map(_.map(id =>
        div(
          Field("Name", input(typ := "text", maxLength := MaxText, controlled(value <-- nameDraft, onInput.mapToValue --> nameDraft))),
          Field("Note", input(typ := "text", maxLength := 500, placeholder := "Brand, size, which one…", controlled(value <-- noteDraft, onInput.mapToValue --> noteDraft))),
          // The aisle locked at the list's store (the trip's, else the last one); clear it to unlock.
          child.maybe <-- view.map(_.filter(v => Kind.storeLike(v.list.kind)).flatMap(_.store)).distinct.map(_.map(store =>
            Field(s"Aisle at $store",
              input(typ := "text", inputMode := "numeric", pattern := "[0-9]*", maxLength := 4, placeholder := "Not known yet",
                controlled(value <-- aisleDraft, onInput.mapToValue --> aisleDraft)),
              hint = "Items with an aisle are listed by aisle while you shop here.",
            )
          )),
          child.maybe <-- kind.map(k => Option.when(Kind.storeLike(k))(div(
            div(cls := tw"mt-4 mb-1 text-sm font-semibold", "Section"),
            div(
              cls := tw"flex flex-wrap gap-2",
              Api.Sections.map(s =>
                button(
                  typ := "button", cls := "chip", s,
                  aria.pressed <-- row.map(_.exists(_.section == s).toString),
                  onClick --> (_ => edit(id, ItemEdit(section = Some(s)))),
                )
              ),
            ),
          ))),
          child.maybe <-- row.map(_.filter(_.sources.nonEmpty).map(r => Text.hint(s"From ${r.sources.mkString(", ")}"))),
          children <-- row.map(_.toList.flatMap(_.recipes)).distinct.map(_.map(recipe =>
            div(Button.quiet(s"Remove ${recipe.title}'s items", onClick --> (_ => { editing.set(None); removeRecipe(recipe) })))
          )),
          div(
            cls := tw"mt-6 flex items-center justify-between gap-2",
            Button.quiet("Remove", onClick --> (_ => { editing.set(None); remove(id) })),
            Button.primary("Save", onClick --> { _ =>
              val r = rowOf(id)
              edit(id, ItemEdit(
                name = Option(nameDraft.now().trim).filter(n => n.nonEmpty && !r.exists(_.name == n)),
                note = Option(noteDraft.now().trim).filter(n => !r.exists(_.note == n)),
              ))
              val typed  = aisleDraft.now().trim
              val wanted = if typed.isEmpty then None else aisleNumber(typed)
              for
                store <- cacheOf(current.now()).now().flatMap(_.store)
                if (typed.isEmpty || wanted.isDefined) && r.exists(_.aisle != wanted)
              do setAisle(current.now(), id, store, wanted)
              editing.set(None)
            }),
          ),
        )
      )),
    )

  // ---- all lists: the overview, a new list, one list's own settings -------------------------

  private def kindIcon(kind: String): String = kind match
    case Kind.Groceries | Kind.Shopping => "🛒"
    case Kind.Packing                   => "🧳"
    case Kind.Gifts                     => "🎁"
    case _                              => "✓"

  private def kindHint(kind: String): String = kind match
    case Kind.Shopping => "Sections in store order, like Groceries."
    case Kind.Packing  => "A checklist to uncheck all at once for the next trip."
    case Kind.Gifts    => "Type “Ana: scarf” to group gifts by person."
    case _             => "Done ones fold away under Done."

  /** Every list as a card (Groceries first), and New list at the bottom in thumb reach. */
  private def overviewScreen: HtmlElement =
    div(
      mainTag(
        h1(cls := "list-title", "Lists"),
        outbox.chip(cls := tw"mt-2"),
        child.maybe <-- failed.signal.map(_.map(e => Text.error(e))),
        child <-- lists.signal.map(_.isDefined).combineWith(lists.problem.signal).distinct.map {
          case (true, _) =>
            div(
              cls := tw"mt-3 flex flex-col gap-2",
              children <-- lists.signal.map(_.getOrElse(Nil).filterNot(_.archived)).split(_.id) { (id, _, l) =>
                router.link(
                  Page.Open(id),
                  cls := "card list-card", cls := tw"m-0! flex min-h-16 items-center gap-3",
                  onClick --> (_ => openedHere = true),
                  span(cls := tw"text-2xl", aria.hidden := true, child.text <-- l.map(s => kindIcon(s.kind))),
                  span(
                    cls := tw"grid min-w-0 flex-1",
                    strong(cls := "list-card-name", child.text <-- l.map(_.name)),
                    span(cls := "muted", cls := tw"truncate text-sm", child.text <-- l.map(s => if s.preview.nonEmpty then s.preview else "Nothing on it")),
                  ),
                  Pill(cls := tw"text-sm!", cls("good") <-- l.map(_.open > 0),
                    aria.label <-- l.map(s => s"${s.open} to go"), child.text <-- l.map(_.open.toString)),
                )
              },
              child.maybe <-- lists.signal.map(_.getOrElse(Nil).filter(_.archived)).map(archived =>
                Option.when(archived.nonEmpty)(detailsTag(
                  cls := tw"mt-4",
                  summaryTag(cls := "muted", s"Archived (${archived.size})"),
                  archived.map(l => button(typ := "button", cls := "card", cls := tw"mt-2", l.name, onClick --> (_ => openList(l.id)))),
                ))
              ),
            )
          case (false, Some(p)) =>
            div(Text.error(p), Option.when(p.startsWith("Sign in"))(Button.primary("Sign in", onClick --> (_ => Pwa.signIn()))))
          case (false, None) => Text.muted("Loading…")
        },
      ),
      FootBar(
        cls := "add-bar",
        Button.primary(cls := tw"flex-1", "New list", onClick --> (_ => { newList.set(""); newListOpen.set(true) })),
      ),
    )

  /** A name and what kind of list it is; it opens straight away. */
  private def newListSheet: HtmlElement =
    Sheet(
      "New list",
      newListOpen.signal,
      () => newListOpen.set(false),
      form(
        onSubmit.preventDefault --> { _ =>
          val name = newList.now().trim
          if name.nonEmpty then { createList(name, newListKind.now()); newList.set("") }
        },
        Field("Name", input(typ := "text", aria.label := "List name", placeholder := "Camping, Christmas, This weekend…", maxLength := 60,
          controlled(value <-- newList, onInput.mapToValue --> newList))),
        div(cls := tw"mt-4 mb-1 text-sm font-semibold", "Kind"),
        kindChips(newListKind.signal, k => newListKind.set(k)),
        Text.hint(child.text <-- newListKind.signal.map(kindHint)),
        div(cls := tw"mt-5 flex justify-end", button(typ := "submit", cls := "button primary", "Make list")),
      ),
    )

  private def kindChips(chosen: Signal[String], choose: String => Unit): HtmlElement =
    div(
      cls := tw"flex flex-wrap gap-2",
      Kind.choices.map((k, name) =>
        button(typ := "button", cls := "chip", s"${kindIcon(k)} $name", aria.pressed <-- chosen.map(c => (c == k).toString), onClick --> (_ => choose(k)))
      ),
    )

  /** The list on screen (not Groceries): rename it, change its look, or archive it. */
  private def listSheet: HtmlElement =
    Sheet(
      "This list",
      listOpen.signal,
      () => listOpen.set(false),
      child.maybe <-- view.map(_.filterNot(_.list.groceries).map(_.list)).map(_.map(l =>
        div(
          EditInPlace(l.name, "Rename this list", cls := tw"text-lg font-semibold")(name => renameList(l.id, name.take(60))),
          div(cls := tw"mt-4 mb-1 text-sm font-semibold", "Kind"),
          kindChips(Val(l.kind), k => setKind(l.id, k)),
          Text.hint(kindHint(l.kind)),
          if l.archived then
            Button("Bring it back", cls := tw"mt-5", onClick --> (_ => setArchived(l.id, false)))
          else
            Button.quiet("Archive this list", cls := tw"mt-5", onClick --> { _ =>
              setArchived(l.id, true)
              Undo.offer(s"${l.name} archived")({ setArchived(l.id, false); openList(l.id) })
              listOpen.set(false)
              openedHere = false
              router.go(Page.Home)
            }),
        )
      )),
    )

  // ---- store awareness: the nearest saved store, and "I'm at this store" -------------------

  /** The store ready to confirm in the picker (the nearest saved one, or the one a link named). */
  private val nearby      = Var(Option.empty[String])
  /** Why it's there: "About 40 m away", "From your arrival Shortcut". */
  private val nearbyWhy   = Var("")
  /** Location may be asked for (not refused, not given yet): "Use my location" shows. */
  private val mayLocate   = Var(false)
  private val locating    = Var(false)

  /** Opens the store picker. A store named by a link is ready to confirm; otherwise, with no trip
    * open and location already allowed (never asked for here), one reading picks the nearest
    * saved store. No location, no saved stores: the picker as it always was.
    */
  private def openStores(named: Option[String]): Unit =
    stores.refresh(); located.refresh()
    nearby.set(None); mayLocate.set(false)
    storesOpen.set(true)
    named match
      case Some(n) =>
        nearby.set(Some(stores.now().getOrElse(Nil).find(_.equalsIgnoreCase(n)).getOrElse(n)))
        nearbyWhy.set("From your arrival Shortcut")
      case None if cacheOf(current.now()).now().exists(_.trip.isEmpty) && Geolocation.available =>
        Geolocation.permission.foreach {
          case "granted" => findNearest()
          case "denied"  => ()
          case _         => mayLocate.set(true) // "prompt", or a browser that won't say
        }
      case None => ()

  /** One foreground reading, sent to the server to name the nearest saved store within reach. */
  private def findNearest(): Unit =
    locating.set(true); mayLocate.set(false)
    Geolocation.here(highAccuracy = true, timeoutMs = 10000, maxAgeMs = 0) // fresh: a car moves 300 m in seconds
      .flatMap(f => Http.post[NearestStore]("/api/stores/nearest", Here(f.latitude, f.longitude, f.accuracy).toJson))
      .onComplete { result =>
        locating.set(false)
        result match
          case scala.util.Success(Right(NearestStore(Some(name), metres))) if storesOpen.now() && nearby.now().isEmpty =>
            nearby.set(Some(name))
            nearbyWhy.set(metres.fold("Nearest saved store")(m => s"About ${math.max(m, 10)} m away"))
          case scala.util.Success(Right(_)) => ()
          case scala.util.Success(Left(e))  => dom.console.info(s"list-nearest: $e")
          case scala.util.Failure(e: Geolocation.Unavailable) => mayLocate.set(!e.denied)
          case scala.util.Failure(e) => dom.console.info(s"list-nearest: ${e.getMessage}")
      }

  /** "I'm at this store": saves the store's spot (only the store's; nothing about who or when). */
  private def saveHere(store: String): Unit =
    locating.set(true)
    Geolocation.here(highAccuracy = true, timeoutMs = 15000, maxAgeMs = 0)
      .flatMap(f => Http.put[List[String]]("/api/stores/place", StorePlace(store, f.latitude, f.longitude, f.accuracy).toJson))
      .onComplete { result =>
        locating.set(false)
        result match
          case scala.util.Success(Right(all)) => located.set(all); toast.show(s"Saved where $store is")
          case scala.util.Success(Left(e))    => toast.show(e)
          case scala.util.Failure(e)          => toast.show(Option(e.getMessage).getOrElse("Your location isn't available right now."))
      }

  private def forgetPlace(store: String): Unit =
    Http.delete[List[String]](s"/api/stores/place?name=${Router.encode(store)}").foreach {
      case Right(all) => located.set(all); toast.show(s"Forgot where $store is")
      case Left(e)    => toast.show(e)
    }

  /** Where you're shopping: the nearest (or named) store ready to confirm, every saved store, or
    * a new one (saved for next time). During a trip, "I'm at <store>" saves where it is.
    */
  private def storeSheet: HtmlElement =
    val tripStore = view.map(_.flatMap(_.trip).flatMap(_.store)).distinct
    Sheet(
      "Where are you shopping?",
      storesOpen.signal,
      () => storesOpen.set(false),
      child.maybe <-- nearby.signal.combineWith(tripStore).map { (n, at) =>
        n.filterNot(name => at.exists(_.equalsIgnoreCase(name))).map(name =>
          Card(
            cls := "on store-nearby", cls := tw"mb-4! flex items-center justify-between gap-3",
            div(cls := tw"min-w-0", strong(name), Text.hint(child.text <-- nearbyWhy.signal)),
            Button.primary("Start here", aria.label := s"Start at $name", cls := tw"shrink-0", onClick --> (_ => startTrip(name))),
          )
        )
      },
      div(
        cls := tw"flex flex-wrap gap-2",
        children <-- stores.signal.combineWith(located.signal, nearby.signal).map { (all, placed, near) =>
          val pinned = placed.getOrElse(Nil).map(_.toLowerCase).toSet
          all.getOrElse(Nil).map(s => button(
            typ := "button", cls := "chip",
            aria.pressed := near.exists(_.equalsIgnoreCase(s)).toString,
            if pinned(s.toLowerCase) then s"📍 $s" else s,
            onClick --> (_ => startTrip(s)),
          ))
        },
      ),
      form(
        cls := tw"mt-4 flex gap-2",
        onSubmit.preventDefault --> { _ =>
          val name = newStore.now().trim
          if name.nonEmpty then { startTrip(name); newStore.set("") }
        },
        input(typ := "text", cls := tw"flex-1", aria.label := "Another store", placeholder := "Another store", maxLength := 60,
          controlled(value <-- newStore, onInput.mapToValue --> newStore)),
        button(typ := "submit", cls := "button", "Go"),
      ),
      // Where stores are: saved by hand, once, while there; used only to pick the nearest.
      child.maybe <-- Val(Geolocation.available).combineWith(tripStore, located.signal, mayLocate.signal, locating.signal).map {
        case (false, _, _, _, _) => None
        case (true, at, placed, may, busy) =>
          val saved = at.exists(a => placed.getOrElse(Nil).exists(_.equalsIgnoreCase(a)))
          val parts: List[HtmlElement] =
            (if busy then List(Text.muted("Finding where you are…")) else Nil) ++
            at.filterNot(_ => busy).map(a => div(
              cls := tw"flex flex-wrap items-center gap-2",
              Button(if saved then "📍 Update this store's spot" else "📍 I'm at this store", onClick --> (_ => saveHere(a))),
              Option.when(saved)(Button.quiet("Forget", onClick --> (_ => forgetPlace(a)))),
            )).toList ++
            Option.when(at.isEmpty && may && !busy && placed.exists(_.nonEmpty))(
              Button.quiet("📍 Use my location", onClick --> (_ => findNearest()))
            ).toList
          Option.when(parts.nonEmpty)(div(
            cls := tw"mt-5 flex flex-col gap-2",
            parts,
            Text.hint(
              if at.isDefined && !saved then s"Saves where ${at.get} is, so Start shopping picks it next time you're here. Only stores' locations are kept, never yours."
              else "Only stores' locations are kept, never yours."
            ),
          ))
      },
    )

  // ---- shared into List (Android's share sheet: GET /share?title&text&url) ------------------

  /** One piece of what was shared: as cut, then as the server reads it (name, amount, section)
    * once it answers. With no signal the piece shows as it was cut.
    */
  private final case class Shared(text: String, name: String, amount: String, section: Option[String], on: Boolean)

  /** None: not on the share screen. */
  private val sharing        = Var(Option.empty[List[Shared]])
  private val shareTo        = Var(GroceriesId)
  private val shareListsOpen = Var(false)
  private val toast          = Toast(2500)

  private def startShare(): Unit =
    val raw    = Router.param("text").filter(_.trim.nonEmpty).orElse(Router.param("title")).getOrElse("")
    val pieces = Api.split(raw).take(MaxPieces).map(_.take(MaxText))
    sharing.set(Some(pieces.map(t => Shared(t, t, "", None, on = true))))
    if pieces.nonEmpty then
      Http.post[List[Parsed]]("/api/parse", ParseRequest(pieces).toJson).foreach {
        case Right(read) =>
          sharing.update(_.map(_.map(s => read.find(_.text == s.text).fold(s)(p => s.copy(name = p.name, amount = p.amount, section = Some(p.section))))))
        case Left(_) => () // offline or refused: the pieces stay as they were cut
      }

  private def listName(id: String, all: Option[List[ListSummary]]): String =
    all.getOrElse(Nil).find(_.id == id).map(_.name).getOrElse(if id == GroceriesId then "Groceries" else "the list")

  private val shareToName: Signal[String] = shareTo.signal.combineWith(lists.signal).map(listName)

  /** Leaves the share screen for `to`, so Back doesn't come back to it. */
  private def leaveShare(to: String): Unit =
    Router.transition {
      sharing.set(None)
      shareListsOpen.set(false)
      router.go(pageOf(to), replace = true)
    }

  private def addShared(): Unit =
    val chosen = sharing.now().getOrElse(Nil).filter(_.on).map(_.text)
    val to     = shareTo.now()
    if chosen.nonEmpty then
      val name = listName(to, lists.now())
      addPieces(to, chosen)
      leaveShare(to)
      toast.show(s"${chosen.size} added to $name")

  private def shareScreen: HtmlElement =
    val count = sharing.signal.map(_.getOrElse(Nil).count(_.on))
    div(
      mainTag(
        div(
          cls := tw"flex items-center justify-between gap-2",
          h1("Shared with List"),
          Button.quiet("Cancel", onClick --> (_ => leaveShare(GroceriesId))),
        ),
        child <-- sharing.signal.map(_.exists(_.isEmpty)).distinct.map {
          case true =>
            div(Text.muted(cls := tw"mt-6", "There was nothing in what was shared to add."),
              Button("Back to List", cls := tw"mt-4", onClick --> (_ => leaveShare(GroceriesId))))
          case false =>
            div(
              div(
                cls := tw"mt-2 flex items-center gap-2",
                span(cls := "muted", "Add to"),
                button(typ := "button", cls := "chip", aria.label := "Choose list",
                  child.text <-- shareToName.map(n => s"$n ▾"),
                  onClick --> (_ => { lists.refresh(); shareListsOpen.set(true) })),
              ),
              div(
                cls := "share-pieces", cls := tw"mt-3",
                // Keyed by what's shown, so a piece is drawn again when the server's reading comes.
                children <-- sharing.signal.map(_.getOrElse(Nil).zipWithIndex).split((s, i) => (i, s.name, s.amount, s.section)) { (key, initial, piece) =>
                  val (i, first) = (key._1, initial._1)
                  Toggle(first.name, piece.map(_._1.on), on => sharing.update(_.map(all => all.updated(i, all(i).copy(on = on)))),
                    hint = Phrase.dotted(first.amount, first.section.getOrElse("")), cls := tw"border-0 border-t border-(--line) py-1")
                },
              ),
            )
        },
      ),
      child.maybe <-- sharing.signal.map(_.exists(_.nonEmpty)).distinct.map(Option.when(_)(
        FootBar(
          Button.primary(
            cls := tw"flex-1",
            disabled <-- count.map(_ == 0),
            child.text <-- count.combineWith(shareToName).map((n, name) => s"Add $n to $name"),
            onClick --> (_ => addShared()),
          ),
        )
      )),
    )

  private def shareListSheet: HtmlElement =
    Menu("Add to which list?", shareListsOpen, lists.signal.combineWith(shareTo.signal).map { (all, chosen) =>
      val open = all.getOrElse(Nil).filterNot(_.archived)
      (if open.exists(_.groceries) then open else ListSummary(GroceriesId, "Groceries", true, false, 0) :: open).map(l =>
        Menu.Item(if l.id == chosen then "✓" else "", l.name, () => shareTo.set(l.id), if l.open > 0 then s"${l.open} to go" else ""))
    })
