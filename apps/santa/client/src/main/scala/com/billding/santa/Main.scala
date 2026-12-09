package com.billding.santa

import com.billding.platform.client.{AppBar, Http, Pwa}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global

/** Secret Santa in the browser: your recipient and their wishes, your own wish list, and, for an
  * organizer, the members, drawing names and who's behind. Two pages: `/` and `/organize/<id>`.
  */
object Main:
  def main(args: Array[String]): Unit =
    Pwa.Offline.register()
    val root = dom.document.getElementById("root")
    root.innerHTML = ""
    val page = dom.window.location.pathname match
      case s"/organize/$id" => Organize(id).view
      case _                => HomePage.view
    render(root, div(AppBar("Secret Santa"), mainTag(page)))

  /** A line saying what just happened, or what went wrong. */
  final class Notice:
    val state = Var(Option.empty[Either[String, String]])
    def ok(message: String): Unit    = state.set(Some(Right(message)))
    def fail(message: String): Unit  = state.set(Some(Left(message)))
    def clear(): Unit                = state.set(None)
    def view: Modifier[HtmlElement] =
      child.maybe <-- state.signal.map(_.map {
        case Left(e)  => p(cls := "error", role := "alert", e)
        case Right(m) => p(cls := "muted", role := "status", m)
      })

object HomePage:
  private val home   = Var(Option.empty[Either[String, Home]])

  private def load(): Unit = Http.get[Home]("/api/home").foreach(r => home.set(Some(r)))

  def view: HtmlElement =
    load()
    div(
      child <-- home.signal.map {
        case None           => p(cls := "muted", "Loading…")
        case Some(Left(e))  => p(cls := "error", e)
        case Some(Right(h)) => page(h)
      }
    )

  private def page(h: Home): HtmlElement =
    div(
      h1("Secret Santa"),
      if h.exchanges.isEmpty then
        p(cls := "muted", s"You're not in a gift exchange yet. When an organizer adds ${h.email}, it'll show up here.")
      else emptyNode,
      h.exchanges.map(exchange),
      if h.canStart then startForm else emptyNode,
    )

  private def exchange(e: ExchangeView): HtmlElement =
    div(
      cls := "exchange",
      h2(e.name),
      if e.organizer then div(cls := "actions", a(cls := "button", href := s"/organize/${e.id}", "Organize")) else emptyNode,
      if e.draws.isEmpty then p(cls := "muted", "Names haven't been drawn yet. You'll get an email from Santa when they are.")
      else e.draws.map(d => drawCard(e, d)),
    )

  private def drawCard(e: ExchangeView, d: MyDraw): HtmlElement =
    val bought  = Var(d.bought)
    val wishes  = Var(d.myWishes.getOrElse(""))
    val notice  = Main.Notice()
    val saving  = Var(false)
    div(
      cls := "card", dataAttr("year") := d.year.toString,
      h3(s"${d.year}", if d.budget.nonEmpty then span(cls := "muted", s" · up to ${d.budget}") else emptyNode),
      d.recipient.fold(emptyNode) { r =>
        div(
          cls := "recipient",
          p("You're Santa for ", strong(cls := "recipient-name", r.name), "."),
          r.wishes match
            case Some(w) => div(p(cls := "label", s"${r.name}'s wish list"), div(cls := "wishes", w))
            case None    => p(cls := "pill waiting", s"${r.name} hasn't written a wish list yet. We'll email you when they do."),
          div(
            cls := "actions",
            button(
              typ := "button", cls := "button",
              cls("primary") <-- bought.signal.map(!_),
              child.text <-- bought.signal.map(if _ then "✓ Bought (undo)" else "I bought it"),
              onClick --> { _ =>
                val next = !bought.now()
                bought.set(next)
                Http.put[Ok](s"/api/draws/${d.id}/bought", SaveBought(next).toJson).foreach {
                  case Left(err) => bought.set(!next); notice.fail(err)
                  case Right(_)  => notice.clear()
                }
              },
            ),
          ),
        )
      },
      if d.receiving then
        div(
          cls := "my-wishes",
          label(cls := "field", forId := s"wishes-${d.id}", "Your wish list"),
          p(cls := "muted", "Only your Santa sees this. A few ideas, sizes, links: whatever helps."),
          textArea(idAttr := s"wishes-${d.id}", controlled(value <-- wishes, onInput.mapToValue --> wishes)),
          div(
            cls := "actions",
            button(
              typ := "button", cls := "button primary", disabled <-- saving,
              child.text <-- saving.signal.map(if _ then "Saving…" else "Save my list"),
              onClick --> { _ =>
                saving.set(true)
                Http.put[Ok](s"/api/draws/${d.id}/wishes", SaveWishes(wishes.now()).toJson).foreach { r =>
                  saving.set(false)
                  r.fold(notice.fail, _ => notice.ok("Saved. Your Santa can see it now."))
                }
              },
            ),
          ),
        )
      else emptyNode,
      notice.view,
    )

  private def startForm: HtmlElement =
    val name   = Var("")
    val budget = Var("")
    val notice = Main.Notice()
    div(
      cls := "start",
      h2("Start a gift exchange"),
      label(cls := "field", forId := "new-name", "Name"),
      input(idAttr := "new-name", typ := "text", placeholder := "e.g. Cousins 2026", controlled(value <-- name, onInput.mapToValue --> name)),
      label(cls := "field", forId := "new-budget", "Spending limit (optional)"),
      input(idAttr := "new-budget", typ := "text", placeholder := "e.g. $50", controlled(value <-- budget, onInput.mapToValue --> budget)),
      div(
        cls := "actions",
        button(typ := "button", cls := "button primary", "Start it", disabled <-- name.signal.map(_.trim.isEmpty),
          onClick --> { _ =>
            Http.post[Created]("/api/exchanges", NewExchange(name.now(), budget.now()).toJson).foreach {
              case Left(e)   => notice.fail(e)
              case Right(id) => dom.window.location.assign(s"/organize/${id.id}")
            }
          }),
      ),
      notice.view,
    )

/** The organizer's page for one exchange. */
final class Organize(id: String):
  private val state = Var(Option.empty[Either[String, Organizer]])
  /** What the last change did; kept here, outside the parts that redraw when the page reloads. */
  private val flash = Main.Notice()

  private def load(): Unit = Http.get[Organizer](s"/api/exchanges/$id").foreach(r => state.set(Some(r)))

  def view: HtmlElement =
    load()
    div(
      p(a(href := "/", "← Back")),
      flash.view,
      child <-- state.signal.map {
        case None           => p(cls := "muted", "Loading…")
        case Some(Left(e))  => p(cls := "error", e)
        case Some(Right(o)) => page(o)
      },
    )

  private def page(o: Organizer): HtmlElement =
    div(
      h1(o.name),
      settings(o),
      membersEditor(o),
      if o.draws.exists(_.year == o.thisYear) then emptyNode else drawSection(o),
      o.draws.map(status),
    )

  private def settings(o: Organizer): HtmlElement =
    val name   = Var(o.name)
    val budget = Var(o.budget)
    val notice = Main.Notice()
    div(
      cls := "card",
      label(cls := "field", forId := "ex-name", "Name"),
      input(idAttr := "ex-name", typ := "text", controlled(value <-- name, onInput.mapToValue --> name)),
      label(cls := "field", forId := "ex-budget", "Spending limit"),
      input(idAttr := "ex-budget", typ := "text", placeholder := "e.g. $50, or leave empty", controlled(value <-- budget, onInput.mapToValue --> budget)),
      div(cls := "actions", button(typ := "button", cls := "button", "Save", onClick --> { _ =>
        Http.put[Ok](s"/api/exchanges/$id", SaveExchange(name.now(), budget.now()).toJson).foreach(_.fold(notice.fail, _ => { flash.ok("Saved."); load() }))
      })),
      notice.view,
    )

  private def membersEditor(o: Organizer): HtmlElement =
    val text   = Var(o.members.map(m => s"${m.name}, ${m.email}, ${m.household}").mkString("\n"))
    val notice = Main.Notice()
    val problems = Var(List.empty[String])
    div(
      h2(s"People (${o.members.size})"),
      p(cls := "muted", "One per line: name, email, household. Nobody draws someone from their own household. They sign in with this email."),
      textArea(idAttr := "members", cls := "members", rows := 8, placeholder := "Ana, ana@example.com, Smith\nBen, ben@example.com, Jones",
        controlled(value <-- text, onInput.mapToValue --> text)),
      div(cls := "actions", button(typ := "button", cls := "button primary", "Save people", onClick --> { _ =>
        Http.put[MembersSaved](s"/api/exchanges/$id/members", SaveMembers(text.now()).toJson).foreach {
          case Left(e) => notice.fail(e)
          case Right(saved) if saved.problems.nonEmpty =>
            problems.set(saved.problems); notice.fail("Nothing saved yet: fix these lines first.")
          case Right(saved) =>
            problems.set(Nil); flash.ok(s"Saved ${saved.members.size} people."); load()
        }
      })),
      notice.view,
      child.maybe <-- problems.signal.map(ps => Option.when(ps.nonEmpty)(ul(cls := "error", ps.map(li(_))))),
    )

  private def letterPicker(choice: Var[String], o: Organizer, idValue: String): HtmlElement =
    select(idAttr := idValue, controlled(value <-- choice, onChange.mapToValue --> choice), o.letters.map(l => option(value := l.id, l.title)))

  private def drawSection(o: Organizer): HtmlElement =
    val letter   = Var(o.letters.headOption.fold("")(_.id))
    val practice = Var(Option.empty[PracticeResult])
    val reveal   = Var(false)
    val confirm  = Var("")
    val notice   = Main.Notice()
    val drawing  = Var(false)
    div(
      h2(s"Draw names for ${o.thisYear}"),
      if !o.canSend then p(cls := "note", "Sending email isn't set up on the server yet, so names can't be drawn.") else emptyNode,
      label(cls := "field", forId := "letter", "Santa's letter"),
      letterPicker(letter, o, "letter"),
      div(cls := "actions", button(typ := "button", cls := "button", "Practice draw", onClick --> { _ =>
        reveal.set(false)
        Http.post[PracticeResult](s"/api/exchanges/$id/practice", Practice(letter.now()).toJson).foreach {
          case Left(e)  => notice.fail(e); practice.set(None)
          case Right(r) => notice.clear(); practice.set(Some(r))
        }
      })),
      child.maybe <-- practice.signal.map(_.map { r =>
        div(
          cls := "card practice",
          p(strong("Practice only."), " Nothing is saved or sent; the real draw is made fresh."),
          button(typ := "button", cls := "button", child.text <-- reveal.signal.map(if _ then "Hide the pairs" else s"Show the ${r.pairs.size} pairs"),
            onClick --> (_ => reveal.update(!_))),
          child.maybe <-- reveal.signal.map(on => Option.when(on)(ul(cls := "pairs", r.pairs.map(p => li(s"${p.giver} → ${p.receiver}"))))),
          p(cls := "label", "The letter, as one person would get it:"),
          pre(cls := "letter", r.sampleLetter),
        )
      }),
      div(
        cls := "card real-draw",
        p(strong("The real draw"), s" emails each of the ${o.members.size} people their person, one every couple of minutes. It can't be undone."),
        label(cls := "field", forId := "confirm", s"Type “${o.name}” to confirm"),
        input(idAttr := "confirm", typ := "text", autoComplete := "off", controlled(value <-- confirm, onInput.mapToValue --> confirm)),
        div(cls := "actions", button(
          typ := "button", cls := "button primary",
          disabled <-- confirm.signal.combineWith(drawing.signal).map((c, d) => d || c.trim != o.name || !o.canSend),
          child.text <-- drawing.signal.map(if _ then "Drawing…" else "Draw names and email everyone"),
          onClick --> { _ =>
            drawing.set(true)
            Http.post[List[DrawStatus]](s"/api/exchanges/$id/draws", StartDraw(o.thisYear, letter.now(), confirm.now()).toJson).foreach { r =>
              drawing.set(false)
              r.fold(notice.fail, _ => { flash.ok("Names drawn. Santa's letters are going out now, one every couple of minutes."); load() })
            }
          },
        )),
      ),
      notice.view,
    )

  private def status(d: DrawStatus): HtmlElement =
    val notice = Main.Notice()
    def mark(done: Boolean, yes: String, no: String) = span(cls := (if done then "pill good" else "pill waiting"), if done then yes else no)
    div(
      cls := "status", dataAttr("year") := d.year.toString,
      h2(s"${d.year}"),
      p(cls := "muted", "Who's done what. Nobody, you included, sees who has whom here."),
      ul(cls := "people", d.people.map { p =>
        li(cls := "card person",
          strong(p.name),
          span(cls := "marks", mark(p.emailed, "Letter sent", "Letter waiting"), mark(p.hasWishes, "Wish list in", "No wish list"), mark(p.bought, "Bought", "Not bought")),
        )
      }),
      div(cls := "actions", button(typ := "button", cls := "button", "Remind people who are behind", onClick --> { _ =>
        if dom.window.confirm("Email everyone who hasn't written a wish list, or whose recipient's list is in and hasn't bought yet?") then
          Http.post[Reminded](s"/api/draws/${d.id}/remind", Remind(true).toJson).foreach {
            case Left(e)  => notice.fail(e)
            case Right(r) => notice.ok(s"Reminded ${r.sent}." + (if r.skipped > 0 then s" ${r.skipped} were already reminded today." else ""))
          }
      })),
      notice.view,
    )
