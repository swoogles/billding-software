package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

/** A panel that slides up from the bottom over the page (styled by platform.css): a handle, a
  * title with a close button, then the content. Closes on the ✕, a tap on the dimmed page, or
  * Escape. It stays in the page while closed, so what's typed in it survives closing.
  *
  * {{{
  * val open = Var(false)
  * Sheet("Create new", open.signal, () => open.set(false), myForm)
  * }}}
  */
object Sheet:
  def apply(title: String, open: Signal[Boolean], onClose: () => Unit, content: Modifier[HtmlElement]*): HtmlElement =
    div(
      cls := "sheet",
      cls("sheet--open") <-- open,
      documentEvents(_.onKeyDown).filter(_.key == "Escape").compose(_.withCurrentValueOf(open)) --> { (_, isOpen) =>
        if isOpen then onClose()
      },
      div(cls := "sheet-backdrop", onClick --> (_ => onClose())),
      div(
        cls := "sheet-panel",
        role := "dialog",
        htmlAttr("aria-modal", com.raquo.laminar.codecs.StringAsIsCodec) := "true",
        aria.label := title,
        div(cls := "sheet-handle"),
        div(
          cls := "sheet-head",
          h2(cls := "sheet-title", title),
          button(typ := "button", cls := "sheet-close", aria.label := "Close", "✕", onClick --> (_ => onClose())),
        ),
        div(cls := "sheet-body", content),
      ),
    )

/** A [[Sheet]] of things to do, each closing it: an icon and a few words a row.
  *
  * {{{
  * val open = Var(false)
  * Menu("Trip options", open, saved.map(s => Seq(Menu.Item("➕", "New trip", () => start()), …)))
  * }}}
  */
object Menu:
  /** `detail` is a quieter line under the label. */
  final case class Item(icon: String, label: String, onTap: () => Unit, detail: String = "")

  def apply(title: String, open: Var[Boolean], items: Signal[Seq[Item]]): HtmlElement =
    Sheet(title, open.signal, () => open.set(false),
      children <-- items.map(_.map(i =>
        button(typ := "button", cls := "menu-item", span(cls := "menu-icon", aria.hidden := true, i.icon),
          span(cls := "toggle-text", span(i.label), if i.detail.nonEmpty then span(cls := "hint", i.detail) else emptyNode),
          onClick --> { _ => open.set(false); i.onTap() })
      )))

/** An app's own settings: a gear in the app bar (between the app's name and Share, in every app)
  * that opens them in a [[Sheet]]. What's inside is up to the app; [[Settings.section]],
  * [[Settings.toggle]] and [[Settings.checkTable]] are the usual parts. Hand it to the app bar
  * with the other extras:
  *
  * {{{
  * val settings = Settings()(Settings.section("Lists", Settings.toggle("Show all", on, set)), Pop.setting)
  * AppBar("My app", settings)
  * settings.open() // from anywhere, e.g. a "Pick your pieces" button
  * }}}
  */
final class Settings private (title: String, content: Seq[Modifier[HtmlElement]]) extends Modifier[HtmlElement]:
  private val isOpen = Var(false)

  def open(): Unit  = { mounted; isOpen.set(true) }
  def close(): Unit = isOpen.set(false)

  /** On the body, not in the bar: the bar sticks, so anything inside it is stacked under the page's
    * bottom tabs.
    */
  private lazy val mounted: Unit =
    val holder = dom.document.createElement("div")
    dom.document.body.appendChild(holder)
    render(holder, Sheet(title, isOpen.signal, () => close(), content*).amend(cls := "settings")): Unit

  /** The gear itself, drawn by [[AppBar]]. */
  def button: HtmlElement =
    com.raquo.laminar.api.L.button(
      typ := "button",
      cls := "bar-icon settings-open",
      com.raquo.laminar.api.L.title := title,
      aria.label := title,
      aria.hasPopup := true,
      Settings.gear,
      onClick --> (_ => open()),
    )

object Settings:
  def apply(title: String = "Settings")(content: Modifier[HtmlElement]*): Settings = new Settings(title, content)

  /** A heading and what's under it. */
  def section(heading: String, mods: Modifier[HtmlElement]*): HtmlElement =
    div(cls := "settings-section", h3(cls := "settings-heading", heading), mods)

  /** One on/off setting, as a switch. */
  def toggle(label: String, on: Signal[Boolean], set: Boolean => Unit, hint: String = ""): HtmlElement =
    Toggle(label, on, set, hint)

  /** One box in a [[checkTable]] row. */
  final case class Cell(on: Signal[Boolean], set: Boolean => Unit)

  /** A row of a [[checkTable]]: a name, a line under it, and one [[Cell]] per column. */
  final case class Row(name: String, detail: String, cells: List[Cell], mods: Modifier[HtmlElement] = emptyMod)

  /** Things down the side, a checkbox per column across: e.g. each piece, "Performing" and
    * "Showing".
    */
  def checkTable(columns: List[String], rows: Seq[Row]): HtmlElement =
    div(
      cls := "check-table",
      role := "table",
      styleProp("--columns") := columns.size.toString,
      div(cls := "check-table-head", role := "row", span(role := "columnheader"), columns.map(c => span(role := "columnheader", c))),
      rows.map { r =>
        div(
          cls := "check-table-row",
          role := "row",
          r.mods,
          span(cls := "check-table-name", role := "rowheader", strong(r.name), if r.detail.nonEmpty then span(cls := "hint", r.detail) else emptyNode),
          r.cells.zip(columns).map { (c, column) =>
            com.raquo.laminar.api.L.label(
              cls := "check-table-cell",
              role := "cell",
              input(typ := "checkbox", aria.label := s"$column: ${r.name}", checked <-- c.on, onClick.mapToChecked --> c.set),
            )
          },
        )
      },
    )

  private def gear: SvgElement =
    import com.raquo.laminar.api.L.svg as s
    s.svg(
      s.viewBox := "0 0 24 24", s.width := "22", s.height := "22", s.fill := "none", s.stroke := "currentColor",
      s.strokeWidth := "2", s.strokeLineCap := "round", s.strokeLineJoin := "round", aria.hidden := true,
      s.circle(s.cx := "12", s.cy := "12", s.r := "3"),
      s.path(s.d := "M19.4 15a1.65 1.65 0 0 0 .33 1.82l.06.06a2 2 0 1 1-2.83 2.83l-.06-.06a1.65 1.65 0 0 0-1.82-.33 1.65 1.65 0 0 0-1 1.51V21a2 2 0 1 1-4 0v-.09A1.65 1.65 0 0 0 9 19.4a1.65 1.65 0 0 0-1.82.33l-.06.06a2 2 0 1 1-2.83-2.83l.06-.06A1.65 1.65 0 0 0 4.68 15a1.65 1.65 0 0 0-1.51-1H3a2 2 0 1 1 0-4h.09A1.65 1.65 0 0 0 4.6 9a1.65 1.65 0 0 0-.33-1.82l-.06-.06a2 2 0 1 1 2.83-2.83l.06.06A1.65 1.65 0 0 0 9 4.68a1.65 1.65 0 0 0 1-1.51V3a2 2 0 1 1 4 0v.09a1.65 1.65 0 0 0 1 1.51 1.65 1.65 0 0 0 1.82-.33l.06-.06a2 2 0 1 1 2.83 2.83l-.06.06A1.65 1.65 0 0 0 19.4 9a1.65 1.65 0 0 0 1.51 1H21a2 2 0 1 1 0 4h-.09a1.65 1.65 0 0 0-1.51 1z"),
    )

/** Tabs fixed along the bottom of the screen, the way phone apps move between their main parts:
  * an icon and a label each, a count badge when something needs a look, and optionally a big
  * round action in the middle (Create). The page under it gets room at the bottom by itself.
  *
  * {{{
  * BottomTabs(
  *   BottomTabs.Tab("Home", "🏠", tabs.is(Home), () => tabs.go(Home)),
  *   BottomTabs.Action("Create", "+", () => openCreate()),
  *   BottomTabs.Tab("Schedule", "📅", tabs.is(Schedule), () => tabs.go(Schedule), badge = unread),
  * )
  * }}}
  */
object BottomTabs:
  sealed trait Item
  final case class Tab(label: String, icon: Modifier[HtmlElement], active: Signal[Boolean], onTap: () => Unit, badge: Signal[Int] = Val(0))
      extends Item
  final case class Action(label: String, icon: Modifier[HtmlElement], onTap: () => Unit) extends Item

  def apply(items: Item*): HtmlElement =
    navTag(
      cls := "bottom-tabs",
      aria.label := "Sections",
      div(cls := "bottom-tabs-row", items.map(render)),
    )

  private def render(item: Item): HtmlElement = item match
    case Tab(label, icon, active, onTap, badge) =>
      button(
        typ := "button",
        cls := "bottom-tab",
        cls("bottom-tab--active") <-- active,
        aria.current <-- active.map(if _ then "page" else "false"),
        onClick --> (_ => onTap()),
        span(
          cls := "bottom-tab-icon",
          span(aria.hidden := true, icon),
          child.maybe <-- badge.map(n => Option.when(n > 0)(span(cls := "bottom-tab-badge", if n > 99 then "99+" else n.toString))),
        ),
        span(cls := "bottom-tab-label", label),
      )
    case Action(label, icon, onTap) =>
      button(
        typ := "button",
        cls := "bottom-tab-create",
        aria.label := label,
        onClick --> (_ => onTap()),
        span(cls := "bottom-tab-create-icon", aria.hidden := true, icon),
      )

/** Which tab is open, kept in the address's #hash: Back steps between tabs, and a reload or a
  * shared link lands on the same one. The first tab has no hash.
  *
  * {{{
  * enum Part { case Home, Videos }
  * val tabs = HashTabs(Part.values.toList, _.toString.toLowerCase)
  * child <-- tabs.signal.map { case Part.Home => ...; case Part.Videos => ... }
  * }}}
  */
final class HashTabs[T](all: List[T], key: T => String):
  private val first = all.head

  private def read(): T =
    val hash = dom.window.location.hash.stripPrefix("#")
    all.find(t => key(t) == hash).getOrElse(first)

  private val current = Var(read())
  dom.window.addEventListener("hashchange", (_: dom.Event) => current.set(read()))
  dom.window.addEventListener("popstate", (_: dom.Event) => current.set(read()))

  val signal: Signal[T] = current.signal

  def is(t: T): Signal[Boolean] = current.signal.map(_ == t)

  def go(t: T): Unit =
    if t != current.now() then
      val loc = dom.window.location
      dom.window.history.pushState(null, "", if t == first then loc.pathname + loc.search else s"#${key(t)}")
      current.set(t)
    dom.window.scrollTo(0, 0)
