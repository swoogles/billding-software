package com.billding.school

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.util.Try

/** School in the browser: the coming lunches as week rows, and adding a month's menu. */
object Main:
  private val CacheKey = "school.lunch"
  private val lunch    = Var(Option.empty[Lunch])
  private val problem  = Var(Option.empty[String])
  private val online   = Var(dom.window.navigator.onLine)
  private val reading  = Var(false)
  private val result   = Var(Option.empty[Either[String, MenuRead]])
  private val linkText = Var("")
  private val open     = Var(Set.empty[String]) // days showing their allergens

  /** Today on this phone, as 2026-12-08. */
  private def today(): String =
    val d = new js.Date()
    f"${d.getFullYear().toInt}%04d-${d.getMonth().toInt + 1}%02d-${d.getDate().toInt}%02d"

  private val todayVar = Var(today())

  private def loadCached(): Unit =
    Try(Option(dom.window.localStorage.getItem(CacheKey))).toOption.flatten.flatMap(_.fromJson[Lunch].toOption).foreach(l => lunch.set(Some(l)))

  private def refresh(): Unit =
    dom.fetch("/api/lunch").toFuture
      .flatMap(r => if r.ok then r.text().toFuture else scala.concurrent.Future.failed(Exception(s"error ${r.status}")))
      .onComplete(_.fold(
        _ => if lunch.now().isEmpty then problem.set(Some("Could not load the menu.")),
        text =>
          text.fromJson[Lunch].foreach { l =>
            lunch.set(Some(l))
            problem.set(None)
            Try(dom.window.localStorage.setItem(CacheKey, text))
          },
      ))

  private def findLink(text: String): Option[String] =
    """https?://[^\s<>"']+""".r.findFirstIn(text).map(_.replaceAll("""[).,;!?]+$""", ""))

  private def addMenu(text: String): Unit =
    findLink(text) match
      case None => result.set(Some(Left("Paste the whole link to the menu PDF, starting with https://")))
      case Some(link) =>
        linkText.set(link)
        reading.set(true)
        result.set(None)
        val init = new dom.RequestInit {}
        init.method = dom.HttpMethod.POST
        init.headers = js.Dictionary("Content-Type" -> "application/json")
        init.body = Map("url" -> link).toJson
        dom.fetch("/api/menus", init).toFuture
          .flatMap(r => r.text().toFuture.map(t => (r.ok, t)))
          .onComplete { done =>
            reading.set(false)
            done.toOption match
              case Some((true, t)) =>
                result.set(Some(t.fromJson[MenuRead].left.map(_ => "Read it, but the reply was odd. Reload to see it.")))
                linkText.set("")
                refresh()
              case Some((false, t)) =>
                result.set(Some(Left(t.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse("Could not read that menu."))))
              case None => result.set(Some(Left("Could not reach the server. Check your connection and try again.")))
          }

  def main(args: Array[String]): Unit =
    dom.window.addEventListener("online", (_: dom.Event) => { online.set(true); refresh() })
    dom.window.addEventListener("offline", (_: dom.Event) => online.set(false))
    // Back to the app the next day: today moves on, so yesterday drops off.
    dom.document.addEventListener("visibilitychange", (_: dom.Event) => if dom.document.visibilityState == "visible" then { todayVar.set(today()); refresh() })
    loadCached()
    refresh()
    // Android's Share menu lands on /share (see the manifest); the link may be inside the text.
    if dom.window.location.pathname == "/share" then
      val params = new dom.URLSearchParams(dom.window.location.search)
      dom.window.history.replaceState(null, "", "/")
      List("url", "text", "title").flatMap(k => Option(params.get(k))).flatMap(findLink).headOption match
        case Some(link) => addMenu(link)
        case None       => result.set(Some(Left("That share didn't include a link. Share the menu PDF's link, or paste it below.")))
    val sw = dom.window.navigator.asInstanceOf[js.Dynamic].serviceWorker
    if !js.isUndefined(sw) && !dom.window.location.hostname.endsWith("localhost") then sw.register("/sw.js")
    val root = dom.document.getElementById("root")
    root.innerHTML = ""
    render(root, app)

  private def app: HtmlElement =
    div(
      headerTag(
        cls := "bar",
        span(cls := "wordmark", img(src := "/icon.svg", alt := "", widthAttr := 26, heightAttr := 26), " School"),
        a(href := "/auth/logout", cls := "link", "Sign out"),
      ),
      mainTag(
        child.maybe <-- online.signal.map(on => Option.unless(on)(p(cls := "note", role := "status", "No signal. This is the menu as last loaded."))),
        child.maybe <-- problem.signal.map(_.map(e => p(cls := "error", e))),
        h1("Lunch"),
        child <-- lunch.signal.combineWith(todayVar.signal).map {
          case (None, _)        => p(cls := "muted", "Loading…")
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
          cls := "banner",
          strong(s"${Schedule.monthName(nextMonth)}'s menu isn't in yet."),
          p("Open the school's menu page, then share the CBCS menu to this app, or copy its link and paste it below."),
          a(href := l.menuPage, target := "_blank", rel := "noreferrer", cls := "button", "Open the menu page"),
        )
      else emptyNode,
      dailyNote.fold(emptyNode)(n => p(cls := "daily muted", n)),
      if rows.isEmpty then p(cls := "muted", "No lunches to show yet.")
      else
        ul(
          cls := "days",
          rows.map {
            case Schedule.Week(label) => li(cls := "week", label)
            case Schedule.NoSchool(text, note) =>
              li(cls := "off", text, note.fold(emptyNode)(n => span(cls := "muted", s" · $n")))
            case Schedule.SchoolDay(day, label, tag) =>
              li(
                cls := "day",
                cls("today") := tag.contains("Today"),
                button(
                  typ := "button",
                  aria.expanded <-- open.signal.map(_.contains(day.date)),
                  onClick --> (_ => open.update(s => if s.contains(day.date) then s - day.date else s + day.date)),
                  span(cls := "when", label, tag.fold(emptyNode)(t => span(cls := "tag", t))),
                  span(cls := "food", day.items.mkString(", ")),
                  if day.vegetarian then span(cls := "veg", title := "Vegetarian", "V") else emptyNode,
                ),
                child.maybe <-- open.signal.map(s =>
                  Option.when(s.contains(day.date))(
                    div(
                      cls := "more",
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
        p(cls := "sources muted", "Menus: ", l.menus.map(m => a(href := s"/menus/${m.month}/pdf", target := "_blank", Schedule.monthName(m.month))).flatMap(x => List(x, span(" · "))).dropRight(1)),
    )

  private def addMenuView: HtmlElement =
    div(
      cls := "add",
      label(forId := "menu-link", "Add a month's menu"),
      div(
        cls := "link-row",
        input(
          idAttr := "menu-link", typ := "url", inputMode := "url", placeholder := "Paste the CBCS menu link", autoCapitalize := "none",
          spellCheck := false, disabled <-- reading,
          controlled(value <-- linkText, onInput.mapToValue --> linkText),
          onKeyDown.filter(_.key == "Enter").preventDefault --> (_ => if !reading.now() then addMenu(linkText.now())),
        ),
        button(typ := "button", cls := "button primary", disabled <-- reading.signal.combineWith(linkText.signal).map((r, t) => r || t.trim.isEmpty),
          child.text <-- reading.signal.map(if _ then "Reading…" else "Read"), onClick --> (_ => addMenu(linkText.now()))),
      ),
      child.maybe <-- reading.signal.map(r => Option.when(r)(p(cls := "muted", "Reading the menu. This takes up to a minute."))),
      child.maybe <-- result.signal.map(_.map {
        case Left(e) => p(cls := "error", role := "alert", e)
        case Right(r) =>
          div(
            cls := "done", role := "status",
            strong(s"Read ${Schedule.monthName(r.month)} ${r.month.take(4)}: ${r.schoolDays} school days, ${r.noSchoolDays} without school."),
            if r.warnings.isEmpty then emptyNode else ul(r.warnings.map(w => li(w))),
            a(href := s"/menus/${r.month}/pdf", target := "_blank", "Check it against the PDF"),
          )
      }),
    )
