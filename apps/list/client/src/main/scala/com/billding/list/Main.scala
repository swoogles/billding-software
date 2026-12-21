package com.billding.list

import com.billding.list.Api.*
import com.billding.platform.client.{AppBar, Ask, Button, Cached, Checklist, Field, Http, LiveUpdates, Outbox, Push, Pwa, Router, Settings, Sheet, Text, Toast, Toggle, Undo}
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.collection.mutable
import scala.concurrent.ExecutionContext.Implicits.global

/** List's page. It opens on Groceries and draws whatever the server sends (sections, rows, amounts
  * and detail lines are all the server's); the page only sends what was typed or tapped.
  */
object Main:
  // ---- where we are ------------------------------------------------------------------------

  private val router = Router[String](
    () => Router.segments() match
      case List("lists", id) => id
      case _                 => GroceriesId,
    id => if id == GroceriesId then "/" else s"/lists/${Router.encode(id)}",
    (_, to) => opened(to),
  )

  private val failed = Var(Option.empty[String])

  private val lists       = Cached[List[ListSummary]]("list.lists", "/api/lists", "Could not load your lists.")
  private val suggestions = Cached[List[String]]("list.suggestions", "/api/suggestions")
  private val stores      = Cached[List[String]]("list.stores", "/api/stores")

  /** Every write waits here until the server has it: with no signal it's drawn at once and sent
    * when the signal comes back. A write the server refuses is said at the top.
    */
  private val outbox = Outbox("list", rejected = r => failed.set(Some(r.error)))
  outbox.keep(lists, suggestions, stores)

  private val views = mutable.Map.empty[String, Cached[ListView]]
  private def cacheOf(id: String): Cached[ListView] =
    views.getOrElseUpdate(id, {
      val c = Cached[ListView](s"list.view.$id", s"/api/lists/$id", "Could not load this list.")
      outbox.keep(c)
      c.start()
      c
    })

  private val current = Var(GroceriesId)
  private val view: Signal[Option[ListView]] = current.signal.flatMapSwitch(id => cacheOf(id).signal)
  private val problem: Signal[Option[String]] = current.signal.flatMapSwitch(id => cacheOf(id).problem.signal)

  private var live = Option.empty[LiveUpdates[Changed]]

  private def opened(id: String): Unit =
    current.set(id)
    live.foreach(_.close())
    live = Some(LiveUpdates.connect[Changed](s"/api/lists/${Router.encode(id)}/live") { c =>
      cacheOf(id).refresh()
      if c.what == "lists" || c.what == "everything" then lists.refresh()
    })

  /** An id made here (crypto.randomUUID, in every browser that runs this page). */
  private def newId(): String = scalajs.js.Dynamic.global.crypto.randomUUID().asInstanceOf[String]

  /** The server's answer to a write (the list as it now is), drawn when nothing else waits. */
  private def drawn(listId: String): String => Unit = text =>
    Http.read[ListView](text).foreach { v => cacheOf(listId).set(v); failed.set(None) }

  /** Changes the drawn copy of a list at once, before the server answers (or while offline). */
  private def change(listId: String)(f: ListView => ListView): Unit = cacheOf(listId).update(f)

  private def rowOf(id: String): Option[Row] = cacheOf(current.now()).now().flatMap(_.sections.flatMap(_.rows).find(_.id == id))

  // ---- writes: all through the Outbox, drawn here first ------------------------------------

  private def add(text: String): Unit = addPieces(current.now(), Api.split(text))

  private def addPieces(listId: String, texts: List[String]): Unit =
    val pieces = texts.map(t => Piece(newId(), t.take(MaxText)))
    if pieces.nonEmpty then
      outbox.post(s"/api/lists/$listId/items", AddItems(pieces).toJson,
        optimistic = change(listId)(Local.added(pieces)),
        reply = text => { drawn(listId)(text); suggestions.refresh() },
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
    val removal = newId()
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
    val trip = Trip(newId(), Some(store), "", new scalajs.js.Date().toISOString())
    outbox.post(s"/api/lists/$listId/trip", StartTrip(trip.id, store).toJson,
      optimistic = { change(listId)(Local.tripAt(trip)); stores.update(all => if all.contains(store) then all else all :+ store) },
      reply = text => { drawn(listId)(text); stores.refresh() },
    )

  /** The trip's id is the open trip's, or one made here: Undo needs no answer from the server. */
  private def doneShopping(): Unit =
    val listId = current.now()
    Ask.dismiss()
    cacheOf(listId).now().foreach { before =>
      val tripId = before.trip.fold(newId())(_.id)
      val count  = before.checked
      outbox.post(s"/api/lists/$listId/done", DoneShopping(Some(tripId)).toJson,
        optimistic = change(listId)(Local.done),
        reply = text => Http.read[Done](text).foreach { d => cacheOf(listId).set(d.view); failed.set(None); suggestions.refresh() },
      )
      Undo.offer(s"$count ${if count == 1 then "item" else "items"} put away")(
        outbox.post(s"/api/trips/$tripId/undo", optimistic = change(listId)(Local.undone(before)), reply = drawn(listId))
      )
    }

  private def createList(name: String): Unit =
    val id = newId()
    outbox.post("/api/lists", NewList(id, name).toJson,
      optimistic = {
        cacheOf(id).set(ListView(ListSummary(id, name, groceries = false, archived = false, open = 0), Nil, None, 0))
        lists.update(_ :+ ListSummary(id, name, groceries = false, archived = false, open = 0))
      },
      reply = text => { drawn(id)(text); lists.refresh() },
    )
    pickerOpen.set(false)
    router.go(id)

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
  private val pickerOpen  = Var(false)
  private val storesOpen  = Var(false)
  private val newList     = Var("")
  private val renameDraft = Var("")
  private val newStore    = Var("")

  def main(args: Array[String]): Unit =
    Pwa.Offline.register()
    lists.start()
    suggestions.start()
    stores.start()
    opened(router.now())
    outbox.start()
    loadHeadsUp()
    if Router.segments() == List("share") then startShare()
    showBadge()
    // The Home Screen icon's shortcuts (WebApp.shortcuts): /?add=1 and /?shopping=1.
    focusAdd = Router.param("add").isDefined
    if Router.param("shopping").isDefined then { stores.refresh(); storesOpen.set(true) }
    if focusAdd || Router.param("shopping").isDefined then dom.window.history.replaceState(null, "", "/")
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
    dom.document.addEventListener("visibilitychange", (_: dom.Event) =>
      if dom.document.visibilityState == "visible" && current.now() != GroceriesId then groceries.refresh()
    )

  private def page: HtmlElement =
    div(
      AppBar("List", settings),
      child <-- sharing.signal.map(_.isDefined).distinct.map(if _ then shareScreen else listScreen),
      itemSheet,
      pickerSheet,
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

  private val settings = Settings()(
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
  )

  private def listScreen: HtmlElement =
    div(
      mainTag(
        cls := "list-main",
        header,
        outbox.chip(cls := tw"mt-2"),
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

  /** The list's name (tap to switch lists) and the trip: Start shopping, or where and Done. */
  private def header: HtmlElement =
    div(
      cls := tw"flex items-center justify-between gap-2 pt-2",
      button(
        typ := "button", cls := "list-switch", aria.label := "Switch list",
        span(child.text <-- view.map(_.fold("List")(_.list.name))), span(cls := "list-switch-caret", aria.hidden := true, "▾"),
        onClick --> (_ => { lists.refresh(); renameDraft.set(cacheOf(current.now()).now().fold("")(_.list.name)); pickerOpen.set(true) }),
      ),
      child.maybe <-- view.map(_.map(v =>
        v.trip match
          case Some(t) =>
            button(typ := "button", cls := "chip", cls := tw"shrink-0", aria.pressed := "true", aria.label := "Change store",
              s"At ${t.store.getOrElse("the store")}", onClick --> (_ => { stores.refresh(); storesOpen.set(true) }))
          case None    => Button("Start shopping", cls := tw"shrink-0", onClick --> (_ => { stores.refresh(); storesOpen.set(true) }))
      )),
    )

  private def body: HtmlElement =
    div(
      child.maybe <-- view.map(_.filter(_.sections.isEmpty).map(v =>
        Text.muted(cls := tw"mt-8 text-center", s"Nothing on ${v.list.name} yet. Add something below.")
      )),
      Checklist[String](
        groups = view.map(_.fold(Nil)(_.sections.map(s => Checklist.Group(Some(s.name), s.rows.map(r =>
          Checklist.Row(r.id, r.name, detail = Option.when(r.detail.nonEmpty || r.note.nonEmpty)(List(r.detail, r.note).filter(_.nonEmpty).mkString(" · ")), checked = r.checked)
        ))))),
        onToggle = toggle,
        onOpen = Some(open),
        openLabel = "Edit",
      ),
      child.maybe <-- view.map(_.map(_.checked).filter(_ > 0)).map(_.map(n =>
        div(cls := tw"mt-6 flex justify-center",
          Button.primary(s"Done shopping ($n)", onClick --> (_ => doneShopping())),
        )
      )),
    )

  private def open(id: String): Unit =
    rowOf(id).foreach { r =>
      nameDraft.set(r.name)
      noteDraft.set(r.note)
      aisleDraft.set(r.aisle.fold("")(_.toString))
      editing.set(Some(id))
    }

  /** One field at the bottom, in thumb reach: "milk, 2 cups flour" adds two. */
  private def addBar: HtmlElement =
    form(
      cls := "add-bar",
      onSubmit.preventDefault --> (_ => { add(draft.now()); draft.set("") }),
      input(
        typ := "text", cls := tw"flex-1", aria.label := "Add items", placeholder := "Add milk, 2 cups flour…",
        listId := "list-suggestions", autoComplete := "off", htmlAttr("enterkeyhint", com.raquo.laminar.codecs.StringAsIsCodec) := "done",
        controlled(value <-- draft, onInput.mapToValue --> draft),
        onMountCallback { ctx =>
          if focusAdd then
            focusAdd = false
            val field = ctx.thisNode.ref
            scalajs.js.timers.setTimeout(0)(field.focus())
        },
      ),
      button(typ := "submit", cls := "button primary", "Add"),
      dataList(idAttr := "list-suggestions", children <-- suggestions.signal.map(_.getOrElse(Nil).map(s => option(value := s)))),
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
          child.maybe <-- view.map(_.flatMap(_.store)).distinct.map(_.map(store =>
            Field(s"Aisle at $store",
              input(typ := "text", inputMode := "numeric", pattern := "[0-9]*", maxLength := 4, placeholder := "Not known yet",
                controlled(value <-- aisleDraft, onInput.mapToValue --> aisleDraft)),
              hint = "Items with an aisle are listed by aisle while you shop here.",
            )
          )),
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

  private def pickerSheet: HtmlElement =
    Sheet(
      "Lists",
      pickerOpen.signal,
      () => pickerOpen.set(false),
      div(
        cls := tw"flex flex-col",
        children <-- lists.signal.combineWith(current.signal).map { (all, here) =>
          all.getOrElse(Nil).filterNot(_.archived).map(l =>
            button(
              typ := "button", cls := "list-pick",
              aria.current := (if l.id == here then "page" else "false"),
              span(l.name), span(cls := "muted", if l.open > 0 then l.open.toString else ""),
              onClick --> (_ => { pickerOpen.set(false); router.go(l.id) }),
            )
          )
        },
      ),
      form(
        cls := tw"mt-4 flex gap-2",
        onSubmit.preventDefault --> { _ =>
          val name = newList.now().trim
          if name.nonEmpty then { createList(name); newList.set("") }
        },
        input(typ := "text", cls := tw"flex-1", aria.label := "New list", placeholder := "New list: packing, gifts…", maxLength := 60,
          controlled(value <-- newList, onInput.mapToValue --> newList)),
        button(typ := "submit", cls := "button", "Create"),
      ),
      // The list you're on, unless it's Groceries: rename or archive it.
      child.maybe <-- view.map(_.filterNot(_.list.groceries).map(_.list).map(l =>
        div(
          cls := tw"mt-6",
          form(
            cls := tw"flex items-end gap-2",
            onSubmit.preventDefault --> { _ =>
              val name = renameDraft.now().trim
              if name.nonEmpty then renameList(l.id, name)
            },
            div(cls := tw"flex-1", Field(s"Rename ${l.name}", input(typ := "text", maxLength := 60, controlled(value <-- renameDraft, onInput.mapToValue --> renameDraft)))),
            button(typ := "submit", cls := "button", "Save"),
          ),
          if l.archived then
            Button("Bring it back", cls := tw"mt-3", onClick --> (_ => setArchived(l.id, false)))
          else
            Button.quiet("Archive this list", cls := tw"mt-3", onClick --> { _ =>
              setArchived(l.id, true)
              Undo.offer(s"${l.name} archived")({ setArchived(l.id, false); router.go(l.id) })
              pickerOpen.set(false)
              router.go(GroceriesId)
            }),
        )
      )),
      child.maybe <-- lists.signal.map(_.getOrElse(Nil).filter(_.archived)).map(archived =>
        Option.when(archived.nonEmpty)(detailsTag(
          cls := tw"mt-6",
          summaryTag(cls := "muted", s"Archived (${archived.size})"),
          archived.map(l => button(typ := "button", cls := "list-pick", span(l.name), onClick --> (_ => { pickerOpen.set(false); router.go(l.id) }))),
        ))
      ),
    )

  /** Where you're shopping: a saved store, or a new one (saved for next time). */
  private def storeSheet: HtmlElement =
    Sheet(
      "Where are you shopping?",
      storesOpen.signal,
      () => storesOpen.set(false),
      div(
        cls := tw"flex flex-wrap gap-2",
        children <-- stores.signal.map(_.getOrElse(Nil).map(s => button(typ := "button", cls := "chip", s, onClick --> (_ => startTrip(s))))),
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
      router.go(to, replace = true)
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
        cls := "list-main",
        div(
          cls := tw"flex items-center justify-between gap-2 pt-2",
          h1(cls := "share-title", "Shared with List"),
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
                cls := "share-pieces",
                // Keyed by what's shown, so a piece is drawn again when the server's reading comes.
                children <-- sharing.signal.map(_.getOrElse(Nil).zipWithIndex).split((s, i) => (i, s.name, s.amount, s.section)) { (key, initial, piece) =>
                  val (i, first) = (key._1, initial._1)
                  Toggle(first.name, piece.map(_._1.on), on => sharing.update(_.map(all => all.updated(i, all(i).copy(on = on)))),
                    hint = List(first.amount, first.section.getOrElse("")).filter(_.nonEmpty).mkString(" · "))
                },
              ),
            )
        },
      ),
      child.maybe <-- sharing.signal.map(_.exists(_.nonEmpty)).distinct.map(Option.when(_)(
        div(
          cls := "add-bar share-bar",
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
    Sheet(
      "Add to which list?",
      shareListsOpen.signal,
      () => shareListsOpen.set(false),
      div(
        cls := tw"flex flex-col",
        children <-- lists.signal.combineWith(shareTo.signal).map { (all, chosen) =>
          val open = all.getOrElse(Nil).filterNot(_.archived)
          (if open.exists(_.groceries) then open else ListSummary(GroceriesId, "Groceries", true, false, 0) :: open).map(l =>
            button(
              typ := "button", cls := "list-pick",
              aria.current := (if l.id == chosen then "page" else "false"),
              span(l.name), span(cls := "muted", if l.open > 0 then l.open.toString else ""),
              onClick --> (_ => { shareTo.set(l.id); shareListsOpen.set(false) }),
            )
          )
        },
      ),
    )
