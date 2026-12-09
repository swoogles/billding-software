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

  /** Free text with its web links tappable (opening in a new tab), the words around them kept. */
  def linked(text: String): List[Modifier[HtmlElement]] =
    Links.split(text).map {
      case Links.Piece.Text(t)        => textToTextNode(t)
      case Links.Piece.Link(label, h) => a(href := h, target := "_blank", rel := "noopener noreferrer nofollow", label)
    }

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

  private def load(): Unit = Http.get[Home]("/api/home").foreach { r =>
    home.set(Some(r))
    r.foreach(h => boards.set(h.exchanges.flatMap(e => e.board.map(e.id -> _)).toMap))
  }

  /** Each exchange's board, refreshed on its own after a save, so the cards (and anything being
    * typed in them) stay as they are.
    */
  private val boards = Var(Map.empty[String, DrawStatus])

  private def refreshBoards(): Unit =
    Http.get[Home]("/api/home").foreach(_.foreach(h => boards.set(h.exchanges.flatMap(e => e.board.map(e.id -> _)).toMap)))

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
      h.exchanges.map(exchange(h.email)),
      if h.canStart then startForm else emptyNode,
    )

  private def exchange(email: String)(e: ExchangeView): HtmlElement =
    val (current, past) = e.draws.partition(_.season.forall(_.active))
    div(
      cls := "exchange",
      h2(e.name),
      e.seasons.headOption.fold(emptyNode)(Seasons.bar),
      // A draw this person isn't in, under the address they signed in with: say so, rather than
      // pretending nothing was drawn.
      e.seasons.find(s => s.active && !s.youreIn).fold(emptyNode) { s =>
        p(cls := "note", s"Names were drawn for ${s.year} on ${Seasons.date(s.startedOn)}, but not for $email. ",
          if e.organizer then "If you were drawn under another address, change it on the Organize page (Change someone's email)."
          else "If you were drawn under another address, sign in with that one, or ask the organizer to change it.")
      },
      if e.organizer then div(cls := "actions", a(cls := "button", href := s"/organize/${e.id}", "Organize")) else emptyNode,
      if e.seasons.isEmpty then p(cls := "muted", "Names haven't been drawn yet. You'll get an email from Santa when they are.") else emptyNode,
      current.map(d => drawCard(e, d)),
      child.maybe <-- boards.signal.map(_.get(e.id).map(Board.view)),
      if past.isEmpty then emptyNode
      else detailsTag(cls := "past", summaryTag("Past years"), past.map(d => drawCard(e, d))),
    )

  private def drawCard(e: ExchangeView, d: MyDraw): HtmlElement =
    // After Christmas a year is kept as it was: read only.
    val open    = d.season.forall(_.active)
    val bought  = Var(d.bought)
    val notice  = Main.Notice()
    div(
      cls := "card", dataAttr("year") := d.year.toString,
      h3(s"${d.year}", if d.budget.nonEmpty then span(cls := "muted", s" · up to ${d.budget}") else emptyNode),
      d.recipient.fold(emptyNode) { r =>
        div(
          cls := "recipient",
          p("You're Santa for ", strong(cls := "recipient-name", r.name), "."),
          r.wishes match
            case Some(w) => div(p(cls := "label", s"${r.name}'s wish list"), div(cls := "wishes", Main.linked(w)))
            case None    => p(cls := "pill waiting", s"${r.name} hasn't written a wish list yet. We'll email you when they do."),
          if !open then p(cls := "muted", if d.bought then "You bought it." else "Not marked bought.")
          else div(
            cls := "actions",
            button(
              typ := "button", cls := "button",
              cls("primary") <-- bought.signal.map(!_),
              child.text <-- bought.signal.map(if _ then "✓ Bought (undo)" else "I bought it"),
              onClick --> { _ =>
                val next = !bought.now()
                // A deliberate tap only: the board shows everyone who has bought.
                val sure =
                  if next then dom.window.confirm(s"Mark your gift for ${r.name} as bought? Everyone's progress board will show that you've bought yours.")
                  else dom.window.confirm("Mark your gift as not bought yet?")
                if sure then
                  bought.set(next)
                  Http.put[Ok](s"/api/draws/${d.id}/bought", SaveBought(next).toJson).foreach {
                    case Left(err) => bought.set(!next); notice.fail(err)
                    case Right(_)  => notice.clear(); refreshBoards()
                  }
              },
            ),
          ),
        )
      },
      if d.receiving && !open then
        div(cls := "my-wishes", p(cls := "label", "Your wish list"), div(cls := "wishes", Main.linked(d.myWishes.filter(_.trim.nonEmpty).getOrElse("(none)"))))
      else if d.receiving then myWishes(d, notice)
      else emptyNode,
      notice.view,
    )

  /** Your own wish list: shown as your Santa sees it (links tappable), with Edit for changes.
    * Saving the same list again just closes the editor; a real change asks first, since your
    * Santa sees it right away and is emailed about it.
    */
  private def myWishes(d: MyDraw, notice: Main.Notice): HtmlElement =
    val saved   = Var(d.myWishes.getOrElse(""))
    val draft   = Var(saved.now())
    val editing = Var(false)
    val saving  = Var(false)
    def save(): Unit =
      if draft.now().trim == saved.now().trim then { editing.set(false); notice.clear() }
      else
        val question =
          if saved.now().trim.isEmpty then "Save your wish list? Your Santa will see it right away, and we'll email them that it's in."
          else if draft.now().trim.isEmpty then "Clear your wish list? Your Santa will no longer see any ideas from you."
          else "Save your changes? Your Santa will see the new list right away, and we'll email them that it changed."
        if dom.window.confirm(question) then
          saving.set(true)
          Http.put[WishesSaved](s"/api/draws/${d.id}/wishes", SaveWishes(draft.now()).toJson).foreach { r =>
            saving.set(false)
            r match
              case Left(err) => notice.fail(err)
              case Right(result) =>
                saved.set(draft.now())
                editing.set(false)
                notice.ok(if result.santaTold then "Saved. Your Santa has been emailed." else "Saved. Your Santa can see it now.")
                refreshBoards()
          }
    div(
      cls := "my-wishes",
      p(cls := "label", "Your wish list"),
      child <-- editing.signal.map {
        case false =>
          div(
            cls := "wishes-view",
            child <-- saved.signal.map(w =>
              if w.trim.isEmpty then p(cls := "muted", "You haven't written one yet.")
              else div(div(cls := "wishes", Main.linked(w)), p(cls := "hint", "This is what your Santa sees."))
            ),
            div(cls := "actions",
              button(typ := "button", cls := "button", child.text <-- saved.signal.map(w => if w.trim.isEmpty then "Write my wish list" else "Edit"),
                onClick --> { _ => draft.set(saved.now()); notice.clear(); editing.set(true) })),
          )
        case true =>
          div(
            cls := "wishes-edit",
            p(cls := "muted", "Only your Santa sees this (and the organizer, who can fill it in for you). A few ideas, sizes, links: whatever helps."),
            textArea(idAttr := s"wishes-${d.id}", aria.label := "Your wish list", controlled(value <-- draft, onInput.mapToValue --> draft)),
            div(cls := "actions",
              button(typ := "button", cls := "button primary", disabled <-- saving,
                child.text <-- saving.signal.map(if _ then "Saving…" else "Save"), onClick --> (_ => save())),
              button(typ := "button", cls := "button", "Cancel", onClick --> { _ => draft.set(saved.now()); editing.set(false) }),
            ),
          )
      },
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

/** Who's done what this year, for everyone in the exchange to see: letters, wish lists, gifts.
  * Names and marks only; nobody sees who has whom.
  */
object Board:
  def mark(done: Boolean, yes: String, no: String): HtmlElement =
    span(cls := (if done then "pill good" else "pill waiting"), if done then yes else no)

  def marks(p: PersonStatus): HtmlElement =
    span(cls := "marks", mark(p.emailed, "Letter sent", "Letter waiting"), mark(p.hasWishes, "Wish list in", "No wish list"), mark(p.bought, "Bought", "Not bought"))

  def view(d: DrawStatus): HtmlElement =
    val wishes = d.people.count(_.hasWishes)
    val bought = d.people.count(_.bought)
    div(
      cls := "board",
      h3(s"Everyone's progress, ${d.year}"),
      p(cls := "muted", s"$wishes of ${d.people.size} wish lists in · $bought of ${d.people.size} gifts bought. Nobody sees who has whom."),
      ul(cls := "people", d.people.map(p => li(cls := "card person", div(cls := "person-head", strong(p.name), marks(p))))),
    )

/** A year's Secret Santa, from the draw to Christmas Day. */
object Seasons:
  private val Months = Vector("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

  /** "2026-12-02" as "Dec 2". */
  def date(iso: String): String =
    iso.split("-").toList match
      case List(_, m, d) => s"${Months(m.toInt - 1)} ${d.toInt}"
      case _             => iso

  def bar(s: Season): HtmlElement =
    if s.active then
      div(cls := "season live", role := "status",
        strong(s"${s.year} Secret Santa is on"),
        span(cls := "season-dates", s"Started ${date(s.startedOn)}, ends Christmas Day"),
        span(cls := "pill good", if s.daysLeft == 0 then "Today!" else if s.daysLeft == 1 then "1 day left" else s"${s.daysLeft} days left"))
    else div(cls := "season over", role := "status", strong(s"${s.year} Secret Santa"), span(cls := "season-dates", "Ended on Christmas Day"))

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
      changeEmailForm(o),
      neverPairsEditor(o),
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

  /** People who mustn't draw each other: humans are messy. */
  private def neverPairsEditor(o: Organizer): HtmlElement =
    val name     = o.members.map(m => m.email -> m.name).toMap
    val giver    = Var(o.members.headOption.fold("")(_.email))
    val receiver = Var(o.members.drop(1).headOption.fold("")(_.email))
    val both     = Var(true)
    val notice   = Main.Notice()
    def save(pairs: List[NeverPair], message: String): Unit =
      Http.put[Ok](s"/api/exchanges/$id/never-pairs", SaveNeverPairs(pairs).toJson).foreach(_.fold(notice.fail, _ => { flash.ok(message); load() }))
    def person(choice: Var[String], idValue: String) =
      select(idAttr := idValue, controlled(value <-- choice, onChange.mapToValue --> choice), o.members.map(m => option(value := m.email, m.name)))
    if o.members.size < 2 then div()
    else
      div(
        h2("Never pair"),
        p(cls := "muted", "People who mustn't draw each other, on top of households", o.lastYear.fold("")(y => s" and last year's ($y) pairs"), "."),
        ul(cls := "never-pairs", o.neverPairs.map { np =>
          li(cls := "card person",
            span(s"${name.getOrElse(np.giver, np.giver)} won't draw ${name.getOrElse(np.receiver, np.receiver)}"),
            button(typ := "button", cls := "button small", "Remove", onClick --> (_ => save(o.neverPairs.filterNot(_ == np), "Removed."))))
        }),
        div(cls := "never-add",
          person(giver, "never-giver"), span(cls := "muted", " won't draw "), person(receiver, "never-receiver"),
          label(cls := "check", input(typ := "checkbox", controlled(checked <-- both, onClick.mapToChecked --> both)), " both ways"),
          button(typ := "button", cls := "button", "Add", onClick --> { _ =>
            val (g, r) = (giver.now(), receiver.now())
            if g == r then notice.fail("Pick two different people.")
            else
              val added = NeverPair(g, r) :: (if both.now() then List(NeverPair(r, g)) else Nil)
              save((o.neverPairs ++ added).distinct, "Added.")
          }),
        ),
        notice.view,
      )

  /** Gives someone a new address, carrying their draws, wishes and rules along with them. */
  private def changeEmailForm(o: Organizer): HtmlElement =
    val who    = Var(o.members.headOption.fold("")(_.email))
    val to     = Var("")
    val notice = Main.Notice()
    if o.members.isEmpty then div()
    else
      div(
        cls := "change-email",
        h2("Change someone's email"),
        p(cls := "muted", "For someone who signs in with a different address than the one listed. Their draws and wish lists move with them."),
        div(cls := "never-add",
          select(idAttr := "change-who", controlled(value <-- who, onChange.mapToValue --> who), o.members.map(m => option(value := m.email, s"${m.name} (${m.email})"))),
          input(idAttr := "change-to", typ := "email", placeholder := "new@example.com", controlled(value <-- to, onInput.mapToValue --> to)),
          button(typ := "button", cls := "button", "Change", disabled <-- to.signal.map(_.trim.isEmpty), onClick --> { _ =>
            Http.put[Ok](s"/api/exchanges/$id/email", ChangeEmail(who.now(), to.now()).toJson)
              .foreach(_.fold(notice.fail, _ => { flash.ok(s"Changed to ${to.now().trim.toLowerCase}."); load() }))
          }),
        ),
        notice.view,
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
    val avoidLast = Var(true)
    div(
      h2(s"Draw names for ${o.thisYear}"),
      if !o.canSend then p(cls := "note", "Sending email isn't set up on the server yet, so names can't be drawn.") else emptyNode,
      label(cls := "field", forId := "letter", "Santa's letter"),
      letterPicker(letter, o, "letter"),
      o.lastYear.fold(emptyNode)(y => label(cls := "check",
        input(typ := "checkbox", idAttr := "avoid-last-year", controlled(checked <-- avoidLast, onClick.mapToChecked --> avoidLast)),
        s" Don't repeat anyone's $y pair")),
      div(cls := "actions", button(typ := "button", cls := "button", "Practice draw", onClick --> { _ =>
        reveal.set(false)
        Http.post[PracticeResult](s"/api/exchanges/$id/practice", Practice(letter.now(), avoidLast.now()).toJson).foreach {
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
            Http.post[List[DrawStatus]](s"/api/exchanges/$id/draws", StartDraw(o.thisYear, letter.now(), confirm.now(), avoidLast.now()).toJson).foreach { r =>
              drawing.set(false)
              r.fold(notice.fail, _ => { flash.ok("Names drawn. Santa's letters are going out now, one every couple of minutes."); load() })
            }
          },
        )),
      ),
      notice.view,
    )

  /** One person's progress, and (while the year is on) their wish list, which the organizer can
    * fill in for them from wherever they posted it. Their Santa is told just as if they'd saved it.
    */
  private def personCard(d: DrawStatus, p: PersonStatus): HtmlElement =
    val open    = d.season.forall(_.active)
    val editing = Var(false)
    val text    = Var(p.wishes.getOrElse(""))
    val saving  = Var(false)
    val notice  = Main.Notice()
    li(cls := "card person", dataAttr("email") := p.email,
      div(cls := "person-head",
        strong(p.name),
        Board.marks(p),
      ),
      if !open then emptyNode
      else
        div(cls := "wish-for",
          button(typ := "button", cls := "button small", child.text <-- editing.signal.map(if _ then "Close" else if p.hasWishes then "Wish list" else "Add their wish list"),
            onClick --> (_ => editing.update(!_))),
          child.maybe <-- editing.signal.map(on => Option.when(on)(div(
            label(cls := "field", forId := s"wishes-for-${p.email}", s"${p.name}'s wish list"),
            textArea(idAttr := s"wishes-for-${p.email}", placeholder := "Paste what they posted", controlled(value <-- text, onInput.mapToValue --> text)),
            div(cls := "actions", button(typ := "button", cls := "button primary", disabled <-- saving,
              child.text <-- saving.signal.map(if _ then "Saving…" else s"Save ${p.name}'s list"),
              onClick --> { _ =>
                saving.set(true)
                Http.put[WishesSaved](s"/api/draws/${d.id}/wishes-for", WishesFor(p.email, text.now()).toJson).foreach { r =>
                  saving.set(false)
                  r.fold(notice.fail, saved =>
                    if !saved.changed then { editing.set(false); notice.clear() }
                    else
                      flash.ok(s"Saved ${p.name}'s wish list. " + (if saved.santaTold then "Their Santa has been emailed." else "Their Santa can see it now."))
                      load()
                  )
                }
              })),
          ))),
          notice.view,
        ),
    )

  private def status(d: DrawStatus): HtmlElement =
    val notice = Main.Notice()
    div(
      cls := "status", dataAttr("year") := d.year.toString,
      h2(s"${d.year}"),
      d.season.fold(emptyNode)(Seasons.bar),
      p(cls := "muted", "Who's done what. Nobody, you included, sees who has whom here."),
      ul(cls := "people", d.people.map(p => personCard(d, p))),
      if !d.season.forall(_.active) then emptyNode
      else div(cls := "actions", button(typ := "button", cls := "button", "Remind people who are behind", onClick --> { _ =>
        if dom.window.confirm("Email everyone who hasn't written a wish list, or whose recipient's list is in and hasn't bought yet?") then
          Http.post[Reminded](s"/api/draws/${d.id}/remind", Remind(true).toJson).foreach {
            case Left(e)  => notice.fail(e)
            case Right(r) => notice.ok(s"Reminded ${r.sent}." + (if r.skipped > 0 then s" ${r.skipped} were already reminded today." else ""))
          }
      })),
      notice.view,
    )
