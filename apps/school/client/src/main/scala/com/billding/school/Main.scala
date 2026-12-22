package com.billding.school

import com.billding.platform.text.*
import com.billding.platform.client.*
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global

/** School in the browser: the coming lunches as week rows, and adding a month's menu. */
object Main:
  private val lunch    = Cached[Lunch]("school.lunch", "/api/lunch", "Could not load the menu.")
  private val problem  = lunch.problem
  private val reading  = Var(false)
  private val result   = Var(Option.empty[Either[String, MenuRead]])
  private val linkText = Var("")
  private val open     = Var(Set.empty[String]) // days showing their allergens

  private val todayVar = Var(Dates.today)

  private def refresh(): Unit = lunch.refresh()

  private def addMenu(text: String): Unit =
    Links.first(text) match
      case None => result.set(Some(Left("Paste the whole link to the menu PDF, starting with https://")))
      case Some(link) =>
        linkText.set(link)
        reading.set(true)
        result.set(None)
        Http.post[MenuRead]("/api/menus", Map("url" -> link).toJson).foreach { done =>
          reading.set(false)
          result.set(Some(done))
          if done.isRight then
            linkText.set("")
            refresh()
        }

  def main(args: Array[String]): Unit =
    // Back to the app the next day: today moves on, so yesterday drops off.
    BackOnScreen { todayVar.set(Dates.today); refresh() }
    lunch.start()
    // Android's Share menu lands on /share (see the manifest); the link may be inside the text.
    if dom.window.location.pathname == "/share" then
      val params = new dom.URLSearchParams(dom.window.location.search)
      dom.window.history.replaceState(null, "", "/")
      List("url", "text", "title").flatMap(k => Option(params.get(k))).flatMap(Links.first).headOption match
        case Some(link) => addMenu(link)
        case None       => result.set(Some(Left("That share didn't include a link. Share the menu PDF's link, or paste it below.")))
    Pwa.Offline.register()
    Page.render(app)

  private def app: HtmlElement =
    div(
      AppBar("School"),
      mainTag(
        child.maybe <-- Online.signal.map(on => Option.unless(on)(Text.note(role := "status", "No signal. This is the menu as last loaded."))),
        child.maybe <-- problem.signal.map(_.map(e => Text.error(e))),
        h1("Lunch"),
        child <-- lunch.signal.combineWith(todayVar.signal).map {
          case (None, _)        => Text.muted("Loading…")
          case (Some(l), today) => lunchView(l, today)
        },
        addMenuView,
      ),
    )

  private def lunchView(l: Lunch, today: String): HtmlElement =
    val rows      = Schedule.rows(l.days, today)
    val upcoming  = l.days.filter(_.date >= today)
    val lastDay   = upcoming.lastOption.map(_.date)
    val latest    = l.menus.lastOption.map(_.month)
    val nextMonth = latest.fold(today.take(7))(Schedule.nextMonth)
    // A week or less of menu left: time to add the next one.
    val runningOut = lastDay.forall(d => Schedule.epochDay(d) - Schedule.epochDay(today) <= 7)
    val dailyNote  = l.menus.find(m => upcoming.headOption.exists(_.date.startsWith(m.month))).orElse(l.menus.lastOption).flatMap(_.dailyNote)
    div(
      if runningOut then
        div(
          cls := "note", cls := tw"mt-2 mb-4",
          strong(s"${Schedule.monthName(nextMonth)}'s menu isn't in yet."),
          p(cls := tw"mt-1 mb-3 text-sm", "Open the school's menu page, then share the CBCS menu to this app, or copy its link and paste it below."),
          a(href := l.menuPage, target := "_blank", rel := "noreferrer", cls := "button", "Open the menu page"),
        )
      else emptyNode,
      dailyNote.fold(emptyNode)(n => Text.hint(n)),
      if rows.isEmpty then Text.muted("No lunches to show yet.")
      else
        ul(
          cls := "list",
          rows.map {
            case Schedule.Week(label) => li(h2(label))
            case Schedule.NoSchool(text, note) =>
              li(cls := "hint", cls := tw"my-4! rounded-xl border border-dashed border-(--line) px-3 py-2", text, note.fold(emptyNode)(n => span(cls := "muted", s" · $n")))
            case Schedule.SchoolDay(day, label, tag) =>
              li(
                cls := "card", cls := tw"mb-1! p-0!",
                cls(tw"border-(--accent)! [box-shadow:inset_4px_0_0_var(--accent)]") := tag.contains("Today"),
                button(
                  typ := "button",
                  cls := tw"grid w-full cursor-pointer grid-cols-[4.6rem_1fr_auto] items-baseline gap-2 border-0 bg-transparent p-3 text-left text-inherit [font:inherit]",
                  aria.expanded <-- open.signal.map(_.contains(day.date)),
                  onClick --> (_ => open.update(s => if s.contains(day.date) then s - day.date else s + day.date)),
                  span(cls := tw"flex flex-col font-bold tabular-nums", label, tag.fold(emptyNode)(t => span(cls := tw"text-xs tracking-wide text-(--accent) uppercase", t))),
                  span(cls := tw"min-w-0", day.items.mkString(", ")),
                  if day.vegetarian then Pill(cls := tw"border-(--veg)! text-(--veg)!", title := "Vegetarian", "V") else emptyNode,
                ),
                child.maybe <-- open.signal.map(s =>
                  Option.when(s.contains(day.date))(
                    div(
                      cls := "hint", cls := tw"m-0! pr-3 pb-3 pl-[5.85rem]",
                      if day.allergens.isEmpty then span(cls := "muted", "No allergens listed")
                      else span("Allergens: ", day.allergens.mkString(", ")),
                      if day.vegetarian then span(" · Vegetarian") else emptyNode,
                      day.note.fold(emptyNode)(n => div(n)),
                    )
                  )
                ),
              )
          },
        ),
      if l.menus.isEmpty then emptyNode
      else
        Text.hint(cls := tw"mt-5!", "Menus: ", l.menus.map(m => a(href := s"/menus/${m.month}/pdf", target := "_blank", Schedule.monthName(m.month))).flatMap(x => List(x, span(" · "))).dropRight(1)),
    )

  private def addMenuView: HtmlElement =
    div(
      cls := tw"mt-8 border-0 border-t border-(--line)",
      label(cls := "field", forId := "menu-link", "Add a month's menu"),
      div(
        cls := "link-row",
        input(
          idAttr := "menu-link", typ := "url", inputMode := "url", placeholder := "Paste the CBCS menu link", autoCapitalize := "none",
          spellCheck := false, disabled <-- reading,
          controlled(value <-- linkText, onInput.mapToValue --> linkText),
          onKeyDown.filter(_.key == "Enter").preventDefault --> (_ => if !reading.now() then addMenu(linkText.now())),
        ),
        Button.primary(disabled <-- reading.signal.combineWith(linkText.signal).map((r, t) => r || t.trim.isEmpty),
          child.text <-- reading.signal.map(if _ then "Reading…" else "Read"), onClick --> (_ => addMenu(linkText.now()))),
      ),
      child.maybe <-- reading.signal.map(r => Option.when(r)(Text.muted("Reading the menu. This takes up to a minute."))),
      child.maybe <-- result.signal.map(_.map {
        case Left(e) => Text.error(role := "alert", e)
        case Right(r) =>
          Card(
            cls := tw"mt-3", role := "status",
            strong(s"Read ${Schedule.monthName(r.month)} ${r.month.take(4)}: ${r.schoolDays} school days, ${r.noSchoolDays} without school."),
            if r.warnings.isEmpty then emptyNode else ul(cls := "muted", cls := tw"my-2 pl-5 text-sm", r.warnings.map(w => li(w))),
            a(href := s"/menus/${r.month}/pdf", target := "_blank", "Check it against the PDF"),
          )
      }),
    )
