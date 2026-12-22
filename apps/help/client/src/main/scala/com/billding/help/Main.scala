package com.billding.help

import com.billding.platform.client.*
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import zio.json.*

object Main:
  private enum Tab:
    case Now, History, Cards, Files
  private val tab = Var(Tab.Now)
  private val state = Var(Option.empty[State])
  private val group = Var(Option.empty[Int])
  private val result = Var(Option.empty[(String, Int)]) // the word, and which card goes with it
  private val daily = Var(false)
  private val busy = Var(false)
  private val error = Var("")
  private val panel = Var(Option.empty[HtmlElement])
  private val showing = Var(false)

  def main(args: Array[String]): Unit =
    Pwa.Offline.register()
    Page.render(div(
      AppBar.compact("Help", settings),
      mainTag(
        messages,
        child <-- state.signal.map {
          case None => Text.muted("Opening Help…")
          case Some(s) => div(
            child.maybe <-- daily.signal.map(on => Option.when(on)(dailyCard(s))),
            child <-- tab.signal.map {
              case Tab.Now     => checkIn(s)
              case Tab.History => history(s)
              case Tab.Cards   => cards(s)
              case Tab.Files   => files(s)
            },
          )
        },
      ),
      BottomTabs(
        BottomTabs.Tab("Check in", "☀", tab.signal.map(_ == Tab.Now), () => go(Tab.Now)),
        BottomTabs.Tab("History", "◷", tab.signal.map(_ == Tab.History), () => go(Tab.History)),
        BottomTabs.Action("Create", "+", () => state.now().foreach(create)),
        BottomTabs.Tab("Cards", "♡", tab.signal.map(_ == Tab.Cards), () => go(Tab.Cards)),
        BottomTabs.Tab("Files", "▤", tab.signal.map(_ == Tab.Files), () => go(Tab.Files)),
      ),
      child.maybe <-- panel.signal,
    ))
    def fromPush(): Unit =
      if dom.window.location.hash == "#daily" then
        daily.set(true)
        dom.window.history.replaceState(null, "", "/")
    fromPush()
    dom.window.addEventListener("hashchange", (_: dom.Event) => fromPush())
    Http.get[State]("/api/me").foreach {
      case Left(msg) => error.set(msg)
      case Right(s) =>
        state.set(Some(s))
        LiveUpdates.connect[String]("/api/live")(msg => if msg == "daily" then daily.set(true))
    }

  private def messages = div(
    child.maybe <-- error.signal.map(msg => Option.when(msg.nonEmpty)(div(Text.error(msg),
      Button.quiet("Reload", onClick --> (_ => dom.window.location.reload()))))),
    child.maybe <-- busy.signal.map(b => Option.when(b)(Text.hint(role := "status", "Saving…"))),
  )

  private def close(): Unit =
    showing.set(false)
    panel.set(None)
    error.set("")

  private def go(t: Tab): Unit =
    close()
    group.set(None)
    result.set(None)
    reroll.set(0)
    naming.set(false)
    daily.set(false)
    tab.set(t)
    dom.window.scrollTo(0, 0)

  private def open(label: String, content: HtmlElement*): Unit =
    error.set("")
    settings.close()
    panel.set(Some(Sheet(label, showing.signal, () => close(), div(cls := tw"grid gap-3 pt-2", content, messages))))
    showing.set(true)

  private def submit[A](request: => Future[Either[String, A]])(success: A => Unit): Unit =
    if !busy.now() then
      busy.set(true)
      error.set("")
      request.recover(_ => Left("Couldn’t save. Please try again.")).foreach { outcome =>
        busy.set(false)
        outcome match
          case Left(msg) => error.set(msg)
          case Right(a) => close(); success(a)
      }

  private def change(s: State, edit: Change)(done: State => Unit): Unit =
    submit(Http.put[State]("/api/me/" + s.revision, edit.toJson)) { saved =>
      state.set(Some(saved))
      done(saved)
    }

  private def action(label: String)(f: => Unit) = Button(label, disabled <-- busy.signal, onClick --> (_ => f))
  private def primary(label: String)(f: => Unit) = Button.primary(label, disabled <-- busy.signal, onClick --> (_ => f))
  private def remove(question: String)(f: => Unit) =
    Button.quiet("Remove", disabled <-- busy.signal, onClick --> (_ => Dialog.confirm(question, yes = "Remove", danger = true)(f)))

  private def create(s: State): Unit = open("What would help?",
    primary("Log a feeling")(go(Tab.Now)), action("Call a friend")(call(s)),
    action("Write a card")(editCard(s)), action("Upload a PDF")(upload(s)))

  private def call(s: State): Unit =
    val names = s.library.friends.map(f => Button.link("tel:" + f.phone, f.name))
    if names.nonEmpty then open("Call a friend", names*)
    else open("Call a friend", Text.muted("Add someone you trust in Settings."),
      primary("Open settings") { close(); settings.open() })

  private val reroll = Var(0)
  private val naming = Var(false)
  /** A check-in was just saved and its word hasn't been shown yet: it ripples that once. */
  private var justSaved = false

  private def checkIn(s: State) =
    val seed = Feelings.seed(s.moments.size, (js.Date.now() / 86400000).toLong)
    val recent = s.moments.take(5).map(_.word).toSet
    def save(g: Int, word: String): Unit =
      daily.set(false)
      change(s, Change.Record(CheckIn(g, 0, Some(word)))) { saved =>
        naming.set(false)
        justSaved = true
        result.set(Some(saved.moments.head.word -> saved.moments.size))
      }
    div(cls := "check", cls := tw"pt-[clamp(0.25rem,5svh,4rem)] text-center", child <-- group.signal.combineWith(result.signal, reroll.signal, naming.signal).map {
      case (Some(g), Some((word, turn)), _, _) =>
        val moment = s.moments.head
        val first = justSaved
        val after = if first then Ripple.after else emptyMod
        val prompt = Feelings.prompt(g, word, seed)
        val note = textArea(cls := tw"min-h-18!", maxLength := 500, placeholder := "A line or two, only if you want…", aria.label := prompt)
        div(cls := "answer", cls := tw"mx-auto grid max-w-104 gap-3", span(cls := tw"text-sm font-semibold text-(--accent)", role := "status", "Check-in saved"), if first then Ripple(h1(cls := tw"m-0!", word)) else h1(cls := tw"m-0!", word),
          onMountCallback(_ => justSaved = false),
          div(cls := "reflect", cls := tw"grid gap-2 border-0 border-t border-(--line) pt-4 pb-1", after, p(cls := tw"m-0 font-serif text-lg italic", moment.prompt.getOrElse(prompt)),
            moment.note.fold(div(cls := tw"grid gap-3", note, action("Keep note") {
              if note.ref.value.trim.isEmpty then error.set("Write a few words first.")
              else state.now().foreach(now => change(now, Change.Note(moment.at, prompt, note.ref.value))(_ => ()))
            }))(n => div(p(cls := tw"m-0 whitespace-pre-wrap", n), Text.hint("Kept with this check-in.")))),
          suggested(s, Some(g), turn, to => result.set(Some(word -> to))).getOrElse(div(cls := "quote", "You can take a moment here.")).amend(after),
          primary("Done")(go(Tab.Now)).amend(after),
          Button.quiet("Undo check-in", after, disabled <-- busy.signal, onClick --> (_ =>
            state.now().foreach(now => change(now, Change.Forget(moment.at))(_ => go(Tab.Now))))),
        )
      case (None, _, _, _) =>
        div(
          steps(1),
          h1(Feelings.opening(seed)),
          Text.muted(cls := tw"mt-2 mb-5", Feelings.nudge(seed)),
          div(cls := "choices", s.library.branches.zipWithIndex.map { (b, i) =>
            Button(cls := "choice", disabled <-- busy.signal,
              span(cls := "motif", aria.hidden := true, List("☼", "≈", "☾", "✳")(i)), span(Feelings.name(i, b.label, seed)),
              onClick --> { _ => daily.set(false); reroll.set(0); naming.set(false); group.set(Some(i)) })
          }),
          Button.quiet("Call a friend", onClick --> (_ => call(s))),
        )
      case (Some(g), None, turn, own) =>
        val words = Feelings.sample(s.library, g, seed + turn * 104729, recent)
        val typed = input(typ := "text", maxLength := 22, placeholder := "Your word", aria.label := "Your word")
        div(
          steps(2),
          h1(Feelings.narrower(seed + turn)),
          Text.muted(cls := tw"mt-2 mb-5", Feelings.name(g, s.library.branches(g).label, seed) + " · Tap a word to save."),
          div(cls := "choices specific", words.map { word =>
            Button(cls := "choice", disabled <-- busy.signal, span(word), onClick --> (_ => save(g, word)))
          }),
          if own then div(cls := "own-word link-row", cls := tw"mx-auto mb-2 max-w-md", typed, primary("Save") {
            val w = typed.ref.value.trim
            if w.isEmpty then error.set("Write a word first.") else save(g, w)
          }, onMountCallback(_ => typed.ref.focus()))
          else div(cls := tw"flex flex-wrap justify-center gap-x-4",
            Button.quiet("↻ Other words", onClick --> (_ => reroll.update(_ + 1))),
            Button.quiet("My own word", onClick --> (_ => naming.set(true)))),
          Button.quiet("Back", onClick --> (_ => group.set(None))),
        )
    })

  /** Which of the two questions this is. */
  private def steps(on: Int) =
    div(cls := tw"mb-4 flex justify-center gap-1", aria.hidden := true, List(1, 2).map(i =>
      span(cls := tw"h-1 w-8 rounded-full", cls := (if i <= on then tw"bg-(--accent)" else tw"bg-(--line)"))))

  /** Something, and what to do with it at the far end. */
  private def between(mods: Modifier[HtmlElement]*) =
    div(cls := tw"flex flex-wrap items-center justify-between gap-1", mods)

  private def source(s: State, c: Highlight) =
    val label = c.document.flatMap(id => s.documents.find(_.id == id)).fold("My note")(_.name)
    span(cls := tw"text-sm text-(--accent)", role := "img", title := label, aria.label := label, if c.document.isDefined then "■" else "●")

  private def quote(s: State, c: Highlight) =
    div(cls := "quote", source(s, c), div(c.text))

  /** A card that suits how they feel. With others that do, dragging it aside or "Another card" shows the next. */
  private def suggested(s: State, group: Option[Int], turn: Int, show: Int => Unit): Option[HtmlElement] =
    s.library.suggest(group, turn).map { c =>
      if s.library.suited(group).size < 2 then quote(s, c)
      else
        val next = Some(SwipeCard.Side("↻", () => show(turn + 1)))
        div(SwipeCard(quote(s, c), left = next, right = next), Button.quiet("Another card", onClick --> (_ => show(turn + 1))))
    }

  private def dailyCard(s: State) =
    Card(cls := "daily", between(strong("Have a moment?"),
      Button.quiet("Dismiss", onClick --> (_ => daily.set(false)))),
      s.library.suggest(None, (js.Date.now() / 86400000).toInt).map(c => quote(s, c)).getOrElse(Text.hint("Time for your daily check-in.")),
      action("Check in now")(go(Tab.Now)))

  private def history(s: State) = div(h1("History"),
    if s.moments.isEmpty then Text.muted("Your saved check-ins will appear here.")
    else div(s.moments.map { m =>
      Card(between(strong(m.word),
        remove("Remove this check-in?")(change(s, Change.Forget(m.at))(_ => ()))),
        Text.hint(m.group + " · " + new js.Date(m.at.toDouble).toLocaleString()),
        m.note.map(n => div(cls := tw"mt-2 border-0 border-l-3 border-(--line) pl-3", m.prompt.map(q => Text.hint(q)), p(cls := tw"m-0 whitespace-pre-wrap", n))))
    }))

  private def cards(s: State) = div(h1("Cards"),
    Text.muted("● My note　 ■ From a document"),
    Actions(primary("Write a card")(editCard(s))),
    s.library.cards.zipWithIndex.map { (c, index) =>
      Card(div(source(s, c), " ", c.text), between(
        Text.hint(c.group.fold("Any feeling")(i => s.library.branches(i).label)),
        Button.quiet("Edit", onClick --> (_ => editCard(s, Some(index)))),
        remove("Remove this card?")(saveLibrary(s, s.library.copy(cards = s.library.cards.patch(index, Nil, 1))))))
    })

  private def saveLibrary(s: State, lib: Library): Unit = change(s, Change.Edit(lib))(_ => ())

  private def editCard(s: State, index: Option[Int] = None, doc: Option[Document] = None, passage: String = ""): Unit =
    val old = index.map(s.library.cards)
    val from = old.flatMap(_.document).orElse(doc.map(_.id))
    val text = textArea(maxLength := 220, value := old.fold(passage)(_.text), placeholder := "One short thought or action…")
    val which = select(option(value := "", "Any feeling"),
      s.library.branches.zipWithIndex.map((b, i) => option(value := i.toString, b.label)),
      value := old.flatMap(_.group).fold("")(_.toString))
    open(if index.isDefined then "Edit card" else "New card",
      Field(if from.isDefined then "Document highlight" else "My note", text, "Up to 220 characters."),
      Field("Show this when I feel", which),
      primary("Save card") {
        val c = Highlight(text.ref.value.trim, which.ref.value.toIntOption, from)
        if c.text.isEmpty then error.set("Write a few words first.")
        else
          val list = index.fold(c :: s.library.cards)(i => s.library.cards.updated(i, c))
          change(s, Change.Edit(s.library.copy(cards = list)))(_ => go(Tab.Cards))
      })

  private def files(s: State) = div(h1("Files"),
    Text.muted("Keep a PDF here and choose a short passage for a card."),
    Actions(primary("Upload a PDF")(upload(s))),
    s.documents.map { d =>
      Card(strong(d.name), Actions(
        Button.link("/api/documents/" + d.id, "Download"),
        action("Add highlight") {
          submit(Http.get[List[String]]("/api/documents/" + d.id + "/excerpts"))(passages => highlights(s, d, passages))
        },
        remove("Remove the PDF and its cards?")(change(s, Change.RemoveDocument(d.id))(_ => ()))))
    })

  private def upload(s: State): Unit =
    val picker = input(typ := "file", accept := "application/pdf,.pdf")
    open("Upload a PDF", Field("Choose a file", picker, "Up to 5 MB and 100 pages. Text stays on this server."),
      primary("Upload") {
        val files = picker.ref.files
        if files.length == 0 || files(0).size > 5 * 1024 * 1024 then error.set("Choose a PDF up to 5 MB.")
        else submit(Browser.upload(files(0), s.revision)) { imported =>
          state.set(Some(imported.state))
          go(Tab.Files)
          highlights(imported.state, imported.document, imported.excerpts)
        }
      })

  private def highlights(s: State, d: Document, excerpts: List[String]): Unit =
    val choices = excerpts.map(t => button(typ := "button", cls := "card", disabled <-- busy.signal, t, onClick --> (_ => editCard(s, doc = Some(d), passage = t))))
    open("Choose a highlight",
      Text.hint(if choices.isEmpty then "No short passages found. You can enter one yourself."
        else "From the first ten pages. Only the cards you save will appear."),
      action("Enter a passage")(editCard(s, doc = Some(d))),
      div(choices))

  private lazy val settings: Settings = Settings()(
    child.maybe <-- state.signal.map(_.map { s =>
      div(
        Settings.section("Daily check-in",
          Text.hint(s.reminder.fold("Off")(r => s"${r.time} · ${r.zone} · " + (if r.push then "Phone notifications" else "While open"))),
          action("Reminder time")(reminder(s))),
        Settings.section("Friends",
          s.library.friends.zipWithIndex.map { (f, i) =>
            between(Button.quiet(f.name, onClick --> (_ => friend(s, Some(i)))),
              remove("Remove this friend?")(saveLibrary(s, s.library.copy(friends = s.library.friends.patch(i, Nil, 1)))))
          }, action("Add a friend")(friend(s))),
        Settings.section("Feeling words",
          div(cls := "word-groups", cls := tw"grid grid-cols-2 gap-3", s.library.branches.zipWithIndex.map((b, i) => action(b.label)(words(s, b, i))))),
        Settings.section("Account", Actions(SignOut.link(cls := "button", "Sign out"))),
        messages,
      )
    }))

  private def friend(s: State, index: Option[Int] = None): Unit =
    val old = index.map(s.library.friends)
    val name = input(typ := "text", maxLength := 48, value := old.fold("")(_.name))
    val phone = input(typ := "tel", maxLength := 32, value := old.fold("")(_.phone))
    val picker = ContactPicker { (label, number) =>
      error.set("")
      name.ref.value = label
      phone.ref.value = number
    }
    val fields = List(
      Field("Name", name), Field("Phone number", phone),
      primary("Save friend") {
        val f = Friend(name.ref.value.trim, phone.ref.value.replaceAll("""[\s\u00a0\u202f().\u2010-\u2013-]""", ""))
        if f.name.length > 48 then error.set("Shorten the name to 48 characters or fewer.")
        else if f.name.isEmpty || !f.phone.matches("[+]?[0-9]{3,15}") then error.set("Enter a name and phone number.")
        else
          val list = index.fold(s.library.friends :+ f)(i => s.library.friends.updated(i, f))
          change(s, Change.Edit(s.library.copy(friends = list)))(_ => settings.open())
      },
    )
    open(if old.isEmpty then "Add a friend" else "Edit friend", (picker.toList ++ fields)*)

  private def words(s: State, branch: Branch, index: Int): Unit =
    def field(word: String) = input(typ := "text", maxLength := 22, value := word)
    val label = field(branch.label)
    val fields = branch.words.map(field)
    open("Feeling words", Field("Group", label),
      div(fields.zipWithIndex.map((el, i) => Field(s"Word ${i+1}", el))),
      primary("Save words") {
        val b = Branch(label.ref.value.trim, fields.map(_.ref.value.trim))
        saveLibrary(s, s.library.copy(branches = s.library.branches.updated(index, b)))
      })

  private def reminder(s: State): Unit =
    val time = input(typ := "time", value := s.reminder.fold("12:00")(_.time))
    val zone = Browser.zone
    def save(endpoint: Option[String]): Future[Either[String, State]] =
      val schedule = Schedule(time.ref.value, zone, endpoint)
      Http.put[State]("/api/me/" + s.revision, (Change.Daily(Some(schedule)): Change).toJson)
    open("Daily check-in", Field("Once a day", time, zone),
      Text.hint("The notification will only say “Have a moment?”"),
      if Browser.supportsPush then primary("Notify me on this device") {
        submit(Browser.subscribe().flatMap {
          case Some(endpoint) => save(Some(endpoint))
          case None => Future.successful(Left("Notifications aren’t available. Check permissions or choose while open."))
        })(saved => state.set(Some(saved)))
      } else Text.hint("For phone alerts, install Help on your Home Screen and open it there."),
      action("Only while Help is open")(submit(save(None))(saved => state.set(Some(saved)))),
      if s.reminder.isDefined then action("Turn off reminder")(change(s, Change.Daily(None))(_ => ())) else div())
