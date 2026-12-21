package com.billding.list

import com.billding.list.Api.*
import com.billding.platform.client.{AppBar, Button, Cached, Checklist, Field, Http, LiveUpdates, Pwa, Router, Sheet, Text, Undo}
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

  private val lists       = Cached[List[ListSummary]]("list.lists", "/api/lists", "Could not load your lists.")
  private val suggestions = Cached[List[String]]("list.suggestions", "/api/suggestions")
  private val stores      = Cached[List[String]]("list.stores", "/api/stores")

  private val views = mutable.Map.empty[String, Cached[ListView]]
  private def cacheOf(id: String): Cached[ListView] =
    views.getOrElseUpdate(id, { val c = Cached[ListView](s"list.view.$id", s"/api/lists/$id", "Could not load this list."); c.start(); c })

  private val current = Var(GroceriesId)
  private val view: Signal[Option[ListView]] = current.signal.flatMapSwitch(id => cacheOf(id).signal)
  private val problem: Signal[Option[String]] = current.signal.flatMapSwitch(id => cacheOf(id).problem.signal)
  private val failed = Var(Option.empty[String])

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

  /** After a write: draw the server's answer, or say what went wrong. */
  private def shown(listId: String)(result: Either[String, ListView]): Unit = result match
    case Right(v) => cacheOf(listId).set(v); failed.set(None)
    case Left(e)  => failed.set(Some(e)); cacheOf(listId).refresh()

  private def rowOf(id: String): Option[Row] = cacheOf(current.now()).now().flatMap(_.sections.flatMap(_.rows).find(_.id == id))

  /** Changes the drawn copy at once, before the server answers. */
  private def locally(f: Row => Option[Row]): Unit =
    val c = cacheOf(current.now())
    c.now().foreach(v => c.set(v.copy(sections = v.sections.map(s => s.copy(rows = s.rows.flatMap(f))).filter(_.rows.nonEmpty))))

  // ---- writes ------------------------------------------------------------------------------

  private def add(text: String): Unit =
    val pieces = text.split("[,\n]").toList.map(_.trim).filter(_.nonEmpty).map(t => Piece(newId(), t.take(MaxText)))
    if pieces.nonEmpty then
      val listId = current.now()
      Http.post[ListView](s"/api/lists/$listId/items", AddItems(pieces).toJson).foreach { r =>
        shown(listId)(r)
        suggestions.refresh()
      }

  private def toggle(id: String): Unit =
    val listId = current.now()
    rowOf(id).foreach { row =>
      val checking = !row.checked
      locally(r => Some(if r.id == id then r.copy(checked = checking) else r))
      Http.post[ListView](s"/api/items/$id/${if checking then "check" else "uncheck"}", "").foreach(shown(listId))
      if checking then Undo.offer(s"${row.name} checked off")(
        Http.post[ListView](s"/api/items/$id/uncheck", "").foreach(shown(listId))
      )
    }

  private def remove(id: String): Unit =
    val listId = current.now()
    rowOf(id).foreach { row =>
      locally(r => Option.when(r.id != id)(r))
      Http.delete[ListView](s"/api/items/$id").foreach(shown(listId))
      Undo.offer(s"${row.name} removed")(Http.post[ListView](s"/api/items/$id/restore", "").foreach(shown(listId)))
    }

  /** Takes one recipe's amounts off Groceries (a row keeps what else is on it), with Undo. */
  private def removeRecipe(recipe: RecipeRef): Unit =
    Http.delete[RecipeRemoved](s"/api/recipes/${Router.encode(recipe.id)}").foreach {
      case Right(r) =>
        cacheOf(GroceriesId).set(r.view)
        failed.set(None)
        r.removal.foreach(id =>
          Undo.offer(s"${recipe.title}'s items removed")(
            Http.post[ListView](s"/api/removals/${Router.encode(id)}/undo", "").foreach(shown(GroceriesId))
          )
        )
      case Left(e) => failed.set(Some(e))
    }

  private def edit(id: String, change: ItemEdit): Unit =
    val listId = current.now()
    Http.put[ListView](s"/api/items/$id", change.toJson).foreach(shown(listId))

  private def startTrip(store: String): Unit =
    val listId = current.now()
    storesOpen.set(false)
    Http.post[ListView](s"/api/lists/$listId/trip", StartTrip(newId(), store).toJson).foreach { r =>
      shown(listId)(r)
      stores.refresh()
    }

  private def doneShopping(): Unit =
    val listId = current.now()
    Http.post[Done](s"/api/lists/$listId/done", "").foreach {
      case Right(d) =>
        cacheOf(listId).set(d.view)
        suggestions.refresh()
        Undo.offer(s"${d.count} ${if d.count == 1 then "item" else "items"} put away")(
          Http.post[ListView](s"/api/trips/${d.tripId}/undo", "").foreach(shown(listId))
        )
      case Left(e) => failed.set(Some(e))
    }

  // ---- the page ----------------------------------------------------------------------------

  private val draft       = Var("")
  private val editing     = Var(Option.empty[String])
  private val nameDraft   = Var("")
  private val noteDraft   = Var("")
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
    val root = Option(dom.document.getElementById("root")).getOrElse(dom.document.body)
    root.innerHTML = ""
    render(root, page)

  private def page: HtmlElement =
    div(
      AppBar("List"),
      mainTag(
        cls := "list-main",
        header,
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
      itemSheet,
      pickerSheet,
      storeSheet,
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
          if name.nonEmpty then
            val id = newId()
            Http.post[ListView]("/api/lists", NewList(id, name).toJson).foreach { r =>
              shown(id)(r)
              if r.isRight then { lists.refresh(); pickerOpen.set(false); router.go(id) }
            }
            newList.set("")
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
              Http.put[ListView](s"/api/lists/${l.id}", Rename(renameDraft.now()).toJson).foreach { r => shown(l.id)(r); lists.refresh() }
            },
            div(cls := tw"flex-1", Field(s"Rename ${l.name}", input(typ := "text", maxLength := 60, controlled(value <-- renameDraft, onInput.mapToValue --> renameDraft)))),
            button(typ := "submit", cls := "button", "Save"),
          ),
          if l.archived then
            Button("Bring it back", cls := tw"mt-3", onClick --> (_ =>
              Http.post[ListView](s"/api/lists/${l.id}/unarchive", "").foreach { r => shown(l.id)(r); lists.refresh() }
            ))
          else
            Button.quiet("Archive this list", cls := tw"mt-3", onClick --> { _ =>
              Http.post[ListView](s"/api/lists/${l.id}/archive", "").foreach { r =>
                shown(l.id)(r)
                lists.refresh()
                Undo.offer(s"${l.name} archived")(
                  Http.post[ListView](s"/api/lists/${l.id}/unarchive", "").foreach { r => shown(l.id)(r); lists.refresh(); router.go(l.id) }
                )
              }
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
