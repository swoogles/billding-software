package com.billding.lines

import com.billding.platform.client.{AppBar, Http, Pwa}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** Learn your lines in the browser. Where you are lives in the query string, so a practice
  * setup can be bookmarked or shared: `?play=hamlet&as=HAMLET&view=first-letters&from=3&to=5`
  * (or `?mine=<id>` for your own script).
  */
object Main:
  final case class Place(play: Option[String], mine: Option[String], as: Option[String], view: View, from: Option[Int], to: Option[Int]):
    def query: String =
      val params = List(play.map("play" -> _), mine.map("mine" -> _), as.map("as" -> _), Some("view" -> view.id).filter(_ => view != View.Full),
        from.map("from" -> _.toString), to.map("to" -> _.toString)).flatten
      if params.isEmpty then "/" else params.map((k, v) => s"$k=${js.URIUtils.encodeURIComponent(v)}").mkString("?", "&", "")

  object Place:
    def fromUrl(): Place =
      val p = new dom.URLSearchParams(dom.window.location.search)
      def get(k: String) = Option(p.get(k)).filter(_.nonEmpty)
      Place(get("play"), get("mine"), get("as"), View.fromId(get("view").getOrElse("full")), get("from").flatMap(_.toIntOption), get("to").flatMap(_.toIntOption))

  val place  = Var(Place.fromUrl())
  val script = Var(Option.empty[Either[String, Script]])

  /** Goes somewhere: a new script is loaded; the same script just re-renders. */
  def go(next: Place, push: Boolean = true): Unit =
    val before = place.now()
    place.set(next)
    if push then dom.window.history.pushState(null, "", next.query) else dom.window.history.replaceState(null, "", next.query)
    if next.play != before.play || next.mine != before.mine then load(next)

  def load(at: Place): Unit =
    script.set(None)
    (at.play, at.mine) match
      case (Some(id), _) =>
        dom.fetch(Plays.path(id)).toFuture
          .flatMap(r => if r.ok then r.text().toFuture.map(Right(_)) else scala.concurrent.Future.successful(Left("That play isn't here.")))
          .recover(_ => Left("Couldn't load the play. Check your connection."))
          .foreach(r => script.set(Some(r.map(Script.parse))))
      case (None, Some(id)) => Http.get[MyScript](s"/api/mine/$id").foreach(r => script.set(Some(r.map(s => Script.parse(s.text)))))
      case _                => ()

  def main(args: Array[String]): Unit =
    // Public pages: a 401 from "your scripts" just means not signed in, not a reason to go sign in.
    Pwa.Offline.register(signInOn401 = false)
    dom.window.addEventListener("popstate", (_: dom.Event) => go(Place.fromUrl(), push = false))
    load(place.now())
    val root = dom.document.getElementById("root")
    root.innerHTML = ""
    render(root, div(
      AppBar("Lines"),
      mainTag(child <-- place.signal.map(p => p.play.isDefined || p.mine.isDefined).distinct.map(if _ then Practicing.view else Library.view)),
      footerTag(cls := "page-foot", Pwa.Offline.status()),
    ))

/** The plays, and your own scripts. */
object Library:
  private val mine    = Var(Option.empty[Either[String, List[MyScriptInfo]]])
  private val draft   = Var("")
  private val notice  = Var(Option.empty[Either[String, String]])

  private def loadMine(): Unit = Http.get[List[MyScriptInfo]]("/api/mine").foreach(r => mine.set(Some(r)))

  def view: HtmlElement =
    loadMine()
    div(
      h1("Learn your lines"),
      p(cls := "muted", "Pick a play and your part. Your lines can show as first letters, first words, or blanks with the cues around them; tap a word to see it. Or have the other parts read aloud and say yours."),
      h2("Plays"),
      div(cls := "plays", Plays.all.map(p => a(cls := "card play", href := s"/?play=${p.id}", p.title,
        onClick.preventDefault --> (_ => Main.go(Main.Place(Some(p.id), None, None, View.Full, None, None)))))),
      h2("Your scripts"),
      child <-- mine.signal.map {
        case None => p(cls := "muted", "Loading…")
        case Some(Left(_)) =>
          p(a(href := "/auth/signin?return=%2F", "Sign in"), " to add your own scripts. They stay private to you.")
        case Some(Right(list)) =>
          div(
            if list.isEmpty then p(cls := "muted", "None yet.") else emptyNode,
            list.map(mineCard),
            addForm,
          )
      },
    )

  private def mineCard(s: MyScriptInfo): HtmlElement =
    def delete(): Unit =
      if dom.window.confirm(s"Delete ${s.title}? This can't be undone.") then
        Http.delete[Map[String, String]](s"/api/mine/${s.id}").foreach(_ => loadMine())
    div(
      cls := "card mine",
      a(href := s"/?mine=${s.id}", s.title, onClick.preventDefault --> (_ => Main.go(Main.Place(None, Some(s.id), None, View.Full, None, None)))),
      button(typ := "button", cls := "button danger small", "Delete", onClick --> (_ => delete())),
    )

  private def addForm: HtmlElement =
    div(
      cls := "add",
      label(cls := "field", forId := "new-script", "Add a script"),
      p(cls := "muted", "Paste it in. Start each speech with the name in capitals and a colon (HAMLET: To be, or not to be.); put stage directions in (parentheses); a first line starting with # is the title, ## and ### are acts and scenes."),
      textArea(idAttr := "new-script", rows := 10, placeholder := "# My play\n\nTAMMY: I'm bored.\n\nCHARLIE: We could play Monopoly?",
        controlled(value <-- draft, onInput.mapToValue --> draft)),
      div(cls := "actions", button(typ := "button", cls := "button primary", "Save script", disabled <-- draft.signal.map(_.trim.isEmpty),
        onClick --> { _ =>
          Http.post[Saved]("/api/mine", SaveScript(draft.now()).toJson).foreach {
            case Left(e) => notice.set(Some(Left(e)))
            case Right(s) =>
              draft.set("")
              notice.set(Some(Right(s"Saved ${s.title}, with ${s.characters} parts.")))
              loadMine()
          }
        })),
      child.maybe <-- notice.signal.map(_.map(_.fold(e => p(cls := "error", role := "alert", e), m => p(cls := "muted", role := "status", m)))),
    )

/** One script, practiced as one character. */
object Practicing:
  def view: HtmlElement =
    div(
      p(a(href := "/", "← All plays", onClick.preventDefault --> (_ => { RunLines.stop(); Main.go(Main.Place(None, None, None, View.Full, None, None)) }))),
      child <-- Main.script.signal.map {
        case None           => p(cls := "muted", "Loading…")
        case Some(Left(e))  => p(cls := "error", e)
        case Some(Right(s)) => page(s)
      },
    )

  private def page(script: Script): HtmlElement =
    val place = Main.place
    div(
      h1(script.title),
      div(
        cls := "controls",
        label(cls := "field", forId := "as", "Your part"),
        select(idAttr := "as",
          option(value := "", "Choose…"),
          script.characters.map(c => option(value := c, c)),
          controlled(value <-- place.signal.map(_.as.getOrElse("")), onChange.mapToValue --> (v => Main.go(place.now().copy(as = Option(v).filter(_.nonEmpty)), push = false))),
        ),
        div(cls := "views", role := "group", aria.label := "How your lines show",
          View.values.toList.map(v => button(typ := "button", cls := "button small", v.label,
            cls("primary") <-- place.signal.map(_.view == v), aria.pressed <-- place.signal.map(p => (p.view == v).toString),
            onClick --> (_ => Main.go(place.now().copy(view = v), push = false))))),
        if script.sections.isEmpty then emptyNode
        else
          div(cls := "range",
            sectionPicker("from", "From", script, place.signal.map(_.from), v => place.now().copy(from = v)),
            sectionPicker("to", "To", script, place.signal.map(_.to), v => place.now().copy(to = v)),
          ),
        div(cls := "actions",
          button(typ := "button", cls := "button", "Show all words", onClick --> (_ => dom.document.querySelectorAll(".word.hidden").foreach(_.classList.add("revealed")))),
          button(typ := "button", cls := "button", "Hide them again", onClick --> (_ => dom.document.querySelectorAll(".word.revealed").foreach(_.classList.remove("revealed")))),
          RunLines.controls(script),
        ),
      ),
      div(
        cls := "script",
        // One listener for every word: tapping a hidden word shows it (and tapping again hides it).
        onClick --> { e =>
          val t = e.target.asInstanceOf[dom.Element]
          if t.classList.contains("hidden") then t.classList.toggle("revealed")
        },
        children <-- place.signal.map(p => (p.as, p.view, p.from, p.to)).distinct.map((as, view, from, to) => blocks(script, as, view, script.range(from, to))),
      ),
      LineNav.view(script),
    )

  private def sectionPicker(id: String, text: String, script: Script, current: Signal[Option[Int]], change: Option[Int] => Main.Place): HtmlElement =
    label(cls := "range-pick", text, " ",
      select(idAttr := s"section-$id",
        option(value := "", if id == "from" then "the start" else "the end"),
        script.sections.zipWithIndex.map((s, i) => option(value := i.toString, s.label)),
        controlled(value <-- current.map(_.fold("")(_.toString)), onChange.mapToValue --> (v => Main.go(change(v.toIntOption), push = false))),
      ))

  def blocks(script: Script, as: Option[String], view: View, range: Range): List[HtmlElement] =
    range.toList.map { i =>
      script.blocks(i) match
        case Block.Heading(level, text) => if level == 2 then h2(cls := "act", idAttr := s"b-$i", text) else h3(cls := "scene", idAttr := s"b-$i", text)
        case Block.Direction(text)      => p(cls := "direction", idAttr := s"b-$i", text)
        case Block.Speech(speakers, lines) =>
          val mine = as.exists(speakers.contains)
          div(
            cls := "speech", cls("mine") := mine, idAttr := s"b-$i",
            div(cls := "speaker", speakers.mkString(" & ")),
            lines.map { line =>
              if !mine then div(cls := (if Script.isDirection(line) then "line direction" else "line"), line)
              else
                div(cls := "line", Practice.words(line, view).flatMap { w =>
                  val word = w.hint.fold(span(cls := "word", w.text))(hint =>
                    span(cls := "word hidden", dataAttr("hint") := hint, styleAttr := s"--len: ${w.text.length}", w.text))
                  List(word, span(" "))
                })
            },
          )
    }

/** « ‹ › » at the bottom: hop to your previous or next line, or ten at a time (the arrow keys
  * step one). In "My lines blank" it brings your cue into view and reads it aloud, so you can
  * answer it; otherwise it brings your line to the middle of the screen.
  */
object LineNav:
  def view(script: Script): HtmlElement =
    val mine = Main.place.signal.map(p => p.as.fold(Vector.empty[Int])(c => script.linesOf(c, script.range(p.from, p.to)))).distinct
    div(child.maybe <-- mine.combineWith(RunLines.running.signal).map((lines, running) => Option.when(lines.nonEmpty && !running)(bar(script, lines))))

  private def bar(script: Script, lines: Vector[Int]): HtmlElement =
    val at = Var(-1)
    def move(by: Int): Unit =
      val next = math.max(0, math.min(lines.size - 1, if at.now() < 0 && by > 0 then by - 1 else at.now() + by))
      at.set(next)
      show(script, lines(next))
    div(
      cls := "linenav", role := "group", aria.label := "Your lines",
      documentEvents(_.onKeyDown).filter(e => !e.target.isInstanceOf[dom.HTMLInputElement] && !e.target.isInstanceOf[dom.HTMLTextAreaElement] && !e.target.isInstanceOf[dom.HTMLSelectElement]) --> { e =>
        e.key match
          case "ArrowRight" => e.preventDefault(); move(1)
          case "ArrowLeft"  => e.preventDefault(); move(-1)
          case _            => ()
      },
      button(typ := "button", cls := "button", aria.label := "Back ten of your lines", "«", onClick --> (_ => move(-10))),
      button(typ := "button", cls := "button", aria.label := "Your previous line", "‹", onClick --> (_ => move(-1))),
      span(cls := "position", child.text <-- at.signal.map(i => if i < 0 then s"${lines.size} lines" else s"${i + 1} of ${lines.size}")),
      button(typ := "button", cls := "button primary", aria.label := "Your next line", "›", onClick --> (_ => move(1))),
      button(typ := "button", cls := "button", aria.label := "Ahead ten of your lines", "»", onClick --> (_ => move(10))),
    )

  private def show(script: Script, i: Int): Unit =
    dom.document.querySelectorAll(".speech.focus").foreach(_.classList.remove("focus"))
    def scroll(id: Int, where: String) =
      Option(dom.document.getElementById(s"b-$id")).foreach(_.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(block = where, behavior = "smooth")))
    Option(dom.document.getElementById(s"b-$i")).foreach(_.classList.add("focus"))
    val place = Main.place.now()
    val cue   = place.as.flatMap(c => script.cueBefore(i, c)).filter(_._1 >= script.range(place.from, place.to).start)
    (place.view, cue) match
      case (View.Cues, Some((j, speech))) =>
        scroll(j, "center")
        RunLines.say(speech)
      case _ => scroll(i, "center")

/** The other parts read aloud by the browser; at each of yours it stops for you to say it. */
object RunLines:
  val running = Var(false)
  val waiting = Var(false)
  private var queue   = List.empty[Int]
  private var script  = Option.empty[Script]

  private def synth: js.Dynamic = dom.window.asInstanceOf[js.Dynamic].speechSynthesis
  def supported: Boolean = !js.isUndefined(dom.window.asInstanceOf[js.Dynamic].speechSynthesis)

  def controls(s: Script): Modifier[HtmlElement] =
    if !supported then emptyNode
    else
      List(
        button(typ := "button", cls := "button primary run", "Read the other parts aloud",
          disabled <-- Main.place.signal.map(_.as.isEmpty).combineWith(running.signal).map(_ || _),
          onClick --> (_ => start(s))),
        child.maybe <-- running.signal.map(on => Option.when(on)(
          div(cls := "runbar", role := "group", aria.label := "Reading the other parts",
            button(typ := "button", cls := "button", "Stop", onClick --> (_ => stop())),
            child.maybe <-- waiting.signal.map(w => Option.when(w)(button(typ := "button", cls := "button primary next", "Said it: go on", onClick --> (_ => next())))),
          ))),
      )

  def start(s: Script): Unit =
    val p = Main.place.now()
    script = Some(s)
    queue = s.range(p.from, p.to).toList.filter(i => s.blocks(i).isInstanceOf[Block.Speech])
    running.set(true)
    play()

  /** Reads one speech aloud now, in its speaker's voice (the cue « ‹ › » lands on). */
  def say(speech: Block.Speech): Unit =
    if supported then
      synth.cancel()
      synth.speak(utterance(speech))

  private def utterance(speech: Block.Speech): js.Dynamic =
    val utter = js.Dynamic.newInstance(dom.window.asInstanceOf[js.Dynamic].SpeechSynthesisUtterance)(speech.lines.filterNot(Script.isDirection).mkString(" "))
    voiceFor(speech.speakers.head).foreach(v => utter.voice = v)
    utter

  def stop(): Unit =
    if supported then synth.cancel()
    running.set(false); waiting.set(false); queue = Nil
    dom.document.querySelectorAll(".speech.current").foreach(_.classList.remove("current"))

  def next(): Unit =
    waiting.set(false)
    queue = queue.drop(1)
    play()

  private def play(): Unit =
    dom.document.querySelectorAll(".speech.current").foreach(_.classList.remove("current"))
    (queue.headOption, script) match
      case (Some(i), Some(s)) if running.now() =>
        Option(dom.document.getElementById(s"b-$i")).foreach { el =>
          el.classList.add("current")
          el.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(block = "center", behavior = "smooth"))
        }
        s.blocks(i) match
          case Block.Speech(speakers, lines) if Main.place.now().as.exists(speakers.contains) => waiting.set(true)
          case speech: Block.Speech =>
            val utter = utterance(speech)
            utter.onend = { (_: js.Any) => if running.now() then next() }: js.Function1[js.Any, Unit]
            synth.speak(utter)
          case _ => next()
      case _ => stop()

  /** Each speaker keeps one voice, from the English ones the browser has. */
  private def voiceFor(speaker: String): Option[js.Dynamic] =
    val voices = synth.getVoices().asInstanceOf[js.Array[js.Dynamic]].toList.filter(_.lang.asInstanceOf[String].startsWith("en"))
    Option.when(voices.nonEmpty)(voices(math.abs(speaker.hashCode) % voices.size))
