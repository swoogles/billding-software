package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import com.raquo.laminar.nodes.ReactiveHtmlElement
import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

/** The pieces every app's page is built from, so an app says what it shows and /platform.css
  * decides how it looks. Every function takes extra Laminar modifiers, so anything here can still
  * get an id, an event handler or one more class.
  *
  * {{{
  * Page("Secret Santa")(
  *   Loaded(home.signal) { h =>
  *     div(h1("Secret Santa"), Section("Start a gift exchange")(Field("Name", input(...)), Actions(Button.primary("Start it", onClick --> ...))))
  *   }
  * )
  * }}}
  */
object Page:
  /** The app bar and the main column. */
  def apply(appName: String, barExtras: Modifier[HtmlElement]*)(content: Modifier[HtmlElement]*): HtmlElement =
    div(AppBar(appName, barExtras*), mainTag(content*))

  /** Mounts `page` in the element with `id`, replacing whatever the HTML put there. */
  def render(page: HtmlElement, id: String = "root"): Unit =
    val root = Option(dom.document.getElementById(id)).getOrElse(dom.document.body)
    root.innerHTML = ""
    com.raquo.laminar.api.L.render(root, page)

/** Buttons: one primary action per screen, plain ones for the rest, danger for what can't be undone. */
object Button:
  type El = ReactiveHtmlElement[dom.HTMLButtonElement]

  def primary(mods: Modifier[El]*): El   = button(typ := "button", cls := "button primary", mods)
  def apply(mods: Modifier[El]*): El     = button(typ := "button", cls := "button", mods)
  def danger(mods: Modifier[El]*): El    = button(typ := "button", cls := "button danger", mods)
  /** Looks like a link, acts like a button: small actions inside a row or a card. */
  def quiet(mods: Modifier[El]*): El     = button(typ := "button", cls := "text-button", mods)
  /** A link that looks like a button. */
  def link(to: String, mods: Modifier[HtmlElement]*): HtmlElement = a(href := to, cls := "button", mods)
  def primaryLink(to: String, mods: Modifier[HtmlElement]*): HtmlElement = a(href := to, cls := "button primary", mods)

/** A row of buttons that wraps on a small screen. */
object Actions:
  def apply(mods: Modifier[HtmlElement]*): HtmlElement = div(cls := "actions", mods)

/** A bordered box on the page: one thing (a recipe, a person, a saying). */
object Card:
  def apply(mods: Modifier[HtmlElement]*): HtmlElement = div(cls := "card", mods)

/** A titled part of a page; the title is the small upper-case heading. */
object Section:
  def apply(title: String, mods: Modifier[HtmlElement]*)(content: Modifier[HtmlElement]*): HtmlElement =
    sectionTag(cls := "section", mods, h2(title), content)

/** A labelled input. Give the control an `idAttr` to link the label to it; one is made otherwise. */
object Field:
  private var next = 0

  def apply(label: String, control: HtmlElement, hint: String = ""): HtmlElement =
    val id = Option(control.ref.id).filter(_.nonEmpty).getOrElse { next += 1; val made = s"field-$next"; control.ref.id = made; made }
    div(
      cls := "field-group",
      com.raquo.laminar.api.L.label(cls := "field", forId := id, label),
      control,
      if hint.nonEmpty then p(cls := "hint", hint) else emptyNode,
    )

/** A button that picks files, handed over as soon as they're chosen (the same one can be chosen again).
  *
  * {{{ FileButton("Choose a PDF", "application/pdf")(files => files.headOption.foreach(choose)) }}}
  */
object FileButton:
  def apply(label: Modifier[HtmlElement], types: String, disabled: Signal[Boolean] = Val(false), multiple: Boolean = false,
      mods: Modifier[HtmlElement]*)(onPick: List[dom.File] => Unit): HtmlElement =
    com.raquo.laminar.api.L.label(
      cls := "button file-button",
      cls("disabled") <-- disabled,
      label,
      input(typ := "file", accept := types, com.raquo.laminar.api.L.multiple := multiple, com.raquo.laminar.api.L.disabled <-- disabled,
        inContext(el => onChange.mapToFiles --> { files => el.ref.value = ""; if files.nonEmpty then onPick(files) })),
      mods,
    )

/** How far along something is, from 0 to 1. */
object Progress:
  def apply(done: Signal[Double], label: String): HtmlElement =
    progressTag(aria.label := label, maxAttr := "1", htmlAttr("value", com.raquo.laminar.codecs.StringAsIsCodec) <-- done.map(_.toString))

/** One on/off choice, as a switch: the label (and a hint under it) on the left, the switch on the
  * right, and a tap anywhere on the row flips it. [[Settings.toggle]] is this.
  *
  * {{{
  * Toggle("Sound effects", sound.signal, sound.set, hint = "Clicks and chimes")
  * }}}
  */
object Toggle:
  def apply(label: String, on: Signal[Boolean], set: Boolean => Unit, hint: String = "", mods: Modifier[HtmlElement]*): HtmlElement =
    // `settings-toggle` is its older name, still styled by some apps' own stylesheets.
    com.raquo.laminar.api.L.label(
      cls := "toggle settings-toggle",
      span(cls := "toggle-text settings-toggle-text", span(label), if hint.nonEmpty then span(cls := "hint", hint) else emptyNode),
      input(typ := "checkbox", role := "switch", cls := "switch", checked <-- on, onClick.mapToChecked --> set),
      mods,
    )

/** Small rounded labels: tags, counts and states. */
object Pill:
  def apply(mods: Modifier[HtmlElement]*): HtmlElement   = span(cls := "pill", mods)
  def good(mods: Modifier[HtmlElement]*): HtmlElement    = span(cls := "pill good", mods)
  def waiting(mods: Modifier[HtmlElement]*): HtmlElement = span(cls := "pill waiting", mods)

/** Text roles: quieter text, a hint under a field, a highlighted note, an error. */
object Text:
  def muted(mods: Modifier[HtmlElement]*): HtmlElement = p(cls := "muted", mods)
  def hint(mods: Modifier[HtmlElement]*): HtmlElement  = p(cls := "hint", mods)
  def note(mods: Modifier[HtmlElement]*): HtmlElement  = p(cls := "note", mods)
  def error(mods: Modifier[HtmlElement]*): HtmlElement = p(cls := "error", role := "alert", mods)

/** Something to pass on or paste elsewhere (a link, a key), with a button that copies it and says
  * so. Where the clipboard refuses, it's selected for copying by hand.
  */
object CopyText:
  def apply(text: String, label: String = "Copy"): HtmlElement =
    val copied = Var(false)
    val shown  = code(text)
    div(
      cls := "copy-text",
      shown,
      Button(
        child.text <-- copied.signal.map(if _ then "Copied" else label),
        onClick --> { _ =>
          Share.copy(text).foreach { done =>
            copied.set(done)
            if done then dom.window.setTimeout(() => copied.set(false), 2500): Unit
            else dom.window.getSelection().selectAllChildren(shown.ref)
          }(using scala.concurrent.ExecutionContext.global)
        },
      ),
    )

/** A message across the page with, usually, one thing to do about it: offline and Retry, an error and
  * ✕. `bad` is for what went wrong.
  *
  * {{{ Alert("No internet connection", Button.quiet("Retry", onClick --> …)) }}}
  *
  * `Alert.of(error)` shows whatever message the Var holds, with a ✕ that empties it.
  */
object Alert:
  def apply(message: Modifier[HtmlElement], action: Modifier[HtmlElement]*): HtmlElement =
    div(cls := "note alert", role := "status", span(cls := "alert-text", message), action)
  def bad(message: Modifier[HtmlElement], action: Modifier[HtmlElement]*): HtmlElement =
    div(cls := "note alert bad", role := "alert", span(cls := "alert-text", message), action)

  /** What went wrong, for as long as `message` says so. */
  def of(message: Var[Option[String]]): Modifier[HtmlElement] = dismissable(message, bad(_, _))
  /** What just happened, for as long as `message` says so. */
  def done(message: Var[Option[String]]): Modifier[HtmlElement] = dismissable(message, apply(_, _))

  private def dismissable(message: Var[Option[String]], show: (String, HtmlElement) => HtmlElement): Modifier[HtmlElement] =
    child.maybe <-- message.signal.map(_.map(show(_,
      Button.quiet("✕", title := "Dismiss", aria.label := "Dismiss", onClick --> (_ => message.set(None))))))

/** A line of text with a ✎ that turns it into a field: Enter or tapping elsewhere saves, Escape or
  * ✕ puts it back. `save` is called only with something new, trimmed and not empty.
  *
  * {{{ EditInPlace(topic.name, "Edit title")(rename) }}}
  */
object EditInPlace:
  def apply(text: String, label: String = "Edit", mods: Modifier[HtmlElement]*)(save: String => Unit): HtmlElement =
    val editing = Var(false)
    val typed   = Var(text)
    def stop(keep: Boolean): Unit = if editing.now() then
      editing.set(false)
      val now = typed.now().trim
      if keep && now.nonEmpty && now != text then save(now)
    div(
      cls := "edit-in-place",
      mods,
      children <-- editing.signal.map {
        case false =>
          List(span(cls := "edit-in-place-text", text), Button.quiet("✎", title := label, aria.label := label, onClick.stopPropagation --> { _ => typed.set(text); editing.set(true) }))
        case true =>
          List(
            input(
              typ := "text", aria.label := label, onMountFocus,
              controlled(value <-- typed, onInput.mapToValue --> typed),
              onBlur --> (_ => stop(keep = true)),
              onKeyDown --> { e => if e.key == "Enter" then stop(keep = true) else if e.key == "Escape" then stop(keep = false) },
            ),
            // Pressing it mustn't take the focus from the field, which would save first.
            Button.quiet("✕", title := "Cancel", aria.label := "Cancel", onMouseDown.preventDefault --> (_ => ()), onClick.stopPropagation --> (_ => stop(keep = false))),
          )
      },
    )

/** A line saying what just happened, or what went wrong. Put `view` where it should show. */
final class Notice:
  val state = Var(Option.empty[Either[String, String]])
  def ok(message: String): Unit   = state.set(Some(Right(message)))
  def fail(message: String): Unit = state.set(Some(Left(message)))
  def clear(): Unit               = state.set(None)
  /** Shows a failure, or clears the line on success. */
  def report(result: Either[String, ?]): Unit = result.fold(fail, _ => clear())
  def view: Modifier[HtmlElement] =
    child.maybe <-- state.signal.map(_.map {
      case Left(e)  => Text.error(e)
      case Right(m) => p(cls := "muted", role := "status", m)
    })

/** "To-do removed · Undo" along the bottom of the page for a few seconds: for deletes, which then
  * happen at once with no question asked, and are put back if the person taps Undo. (Asking
  * first, every time, teaches people to tap OK without reading; see [[Dialog.confirm]] for what
  * truly can't be undone.) A newer offer replaces an older one, whose delete then simply stands.
  *
  * {{{
  * remove(todo)
  * Undo.offer("To-do removed")(putBack(todo))
  * }}}
  */
object Undo:
  val Seconds = 6

  private final case class Offer(n: Int, message: String, undo: () => Unit)
  private val current = Var(Option.empty[Offer])
  private var count   = 0

  private lazy val host: Unit =
    val holder = dom.document.createElement("div")
    dom.document.body.appendChild(holder)
    render(holder, div(
      cls := "undo-host",
      child.maybe <-- current.signal.map(_.map(o =>
        div(cls := "undo-bar", role := "status",
          span(o.message),
          button(typ := "button", cls := "undo-button", "Undo", onClick --> (_ => { current.set(None); o.undo() })),
        )
      )),
    )): Unit

  def offer(message: String)(undo: => Unit): Unit =
    host
    count += 1
    val n = count
    current.set(Some(Offer(n, message, () => undo)))
    scalajs.js.timers.setTimeout(Seconds * 1000)(if current.now().exists(_.n == n) then current.set(None)): Unit

/** A short question along the bottom of the page that doesn't block it: a line of text, one field
  * and Save / Skip, while the page underneath keeps working (keep tapping, scrolling, typing). It
  * stays until it's answered or skipped, or until a newer question (or [[dismiss]]) replaces it;
  * a replaced question is neither answered nor skipped. The field isn't focused by itself, so the
  * phone's keyboard comes up only when the person taps it. It sits just above an [[Undo]] bar
  * when both show. An empty answer, or one `valid` turns down, isn't sent.
  *
  * {{{
  * Ask("What aisle is milk on?", label = "Aisle", numeric = true)(answer = a => lock(a.toInt), skip = () => skipped())
  * }}}
  */
object Ask:
  private final case class Question(
    n: Int, text: String, label: String, numeric: Boolean, save: String, skip: String,
    valid: String => Boolean, onAnswer: String => Unit, onSkip: () => Unit,
  )
  private val current = Var(Option.empty[Question])
  private var count   = 0

  /** Whether a question is showing (a page can make room for it). */
  val showing: Signal[Boolean] = current.signal.map(_.isDefined)

  private lazy val host: Unit =
    val holder = dom.document.createElement("div")
    dom.document.body.appendChild(holder)
    render(holder, div(
      cls := "ask-host",
      child.maybe <-- current.signal.distinctBy(_.map(_.n)).map(_.map(bar)),
    )): Unit

  private def bar(q: Question): HtmlElement =
    val typed   = Var("")
    val refused = Var(false)
    def answer(): Unit =
      val a = typed.now().trim
      if a.isEmpty || !q.valid(a) then refused.set(true)
      else
        dom.document.activeElement match
          case e: dom.html.Element => e.blur()
          case _                   =>
        close(q.n)
        q.onAnswer(a)
    form(
      cls := "ask-bar", role := "group", aria.label := q.text,
      onSubmit.preventDefault --> (_ => answer()),
      span(cls := "ask-text", q.text),
      div(
        cls := "ask-controls",
        input(
          typ := "text", cls := "ask-input", aria.label := q.label, placeholder := q.label, autoComplete := "off",
          maxLength := (if q.numeric then 4 else 200),
          Option.when(q.numeric)(Seq(inputMode := "numeric", pattern := "[0-9]*")),
          htmlAttr("enterkeyhint", com.raquo.laminar.codecs.StringAsIsCodec) := "done",
          aria.invalid <-- refused.signal.map(_.toString),
          controlled(value <-- typed, onInput.mapToValue --> { v => typed.set(v); refused.set(false) }),
        ),
        button(typ := "submit", cls := "button primary", q.save),
        button(typ := "button", cls := "text-button ask-skip", q.skip, onClick --> (_ => { close(q.n); q.onSkip() })),
      ),
    )

  private def close(n: Int): Unit = if current.now().exists(_.n == n) then current.set(None)

  def apply(
    question: String,
    label: String = "Answer",
    numeric: Boolean = false,
    save: String = "Save",
    skip: String = "Skip",
    valid: String => Boolean = _ => true,
  )(answer: String => Unit, onSkip: () => Unit = () => ()): Unit =
    host
    count += 1
    current.set(Some(Question(count, question, label, numeric, save, skip, valid, answer, onSkip)))

  /** Takes the question away (neither answered nor skipped). */
  def dismiss(): Unit = current.set(None)

/** A bar that stays along the bottom of the screen, in thumb reach: a field to add with, or a few
  * buttons. The page makes room for it, it rides on top of the phone's keyboard, and [[Undo]] and
  * [[Ask]] sit just above it. One row of full-size controls. (An app's main sections are
  * [[BottomTabs]] instead.)
  */
object FootBar:
  def apply(mods: Modifier[HtmlElement]*): HtmlElement = div(cls := "foot-bar", mods)
  def form(mods: Modifier[HtmlElement]*): HtmlElement  = com.raquo.laminar.api.L.form(cls := "foot-bar", mods)

/** Something fetched from the server: still coming, failed, or here. */
object Loaded:
  type State[A] = Option[Either[String, A]]

  /** A Var that fills in once `fetch` answers; call the returned `reload` to fetch again. */
  def fetch[A](fetch: => Future[Either[String, A]]): (Var[State[A]], () => Unit) =
    val state            = Var(Option.empty[Either[String, A]])
    def reload(): Unit   = fetch.foreach(r => state.set(Some(r)))
    reload()
    (state, () => reload())

  /** "Loading…", the error, or `render` of what came back. */
  def apply[A](state: Signal[State[A]])(render: A => HtmlElement): HtmlElement =
    div(child <-- state.map {
      case None           => Text.muted("Loading…")
      case Some(Left(e))  => Text.error(e)
      case Some(Right(a)) => render(a)
    })

/** A question drawn over the page, in the page's own style rather than the browser's. Built on
  * the native `<dialog>`: focus stays inside it, and Escape, the back gesture or a tap outside it
  * count as "no".
  *
  * {{{
  * // In place of `if dom.window.confirm("Delete it?") then delete()`:
  * Dialog.confirm("Delete it?", yes = "Delete", danger = true)(delete())
  *
  * // For something big, the person types a phrase before the button works:
  * Dialog.confirm("Clear the schedule?", yes = "Clear it", danger = true, typeFirst = "unschedule all")(clear())
  *
  * // Shown while a signal says so (it opens when mounted):
  * child.maybe <-- pending.signal.map(_.map(p => Dialog(s"Leave ${p.name}?", onYes = () => leave(p), onNo = () => pending.set(None))))
  * }}}
  */
object Dialog:
  def apply(
    title: String,
    message: String = "",
    yes: String = "OK",
    no: String = "Cancel",
    danger: Boolean = false,
    onYes: () => Unit,
    onNo: () => Unit,
    typeFirst: String = "",
  ): HtmlElement =
    val typed = Var("")
    val ready = typed.signal.map(_.trim.equalsIgnoreCase(typeFirst))
    def answer(el: dom.html.Element, next: () => Unit): Unit =
      el.asInstanceOf[scalajs.js.Dynamic].close()
      next()
    htmlTag("dialog")(
      cls := "dialog",
      aria.label := title,
      onMountCallback(ctx => ctx.thisNode.ref.asInstanceOf[scalajs.js.Dynamic].showModal()),
      // Escape and the back gesture.
      eventProp[dom.Event]("cancel") --> { e => e.preventDefault(); answer(e.target.asInstanceOf[dom.html.Element], onNo) },
      // A tap on the backdrop lands on the dialog itself, never on what's inside it.
      onClick --> { e => if e.target == e.currentTarget then answer(e.currentTarget.asInstanceOf[dom.html.Element], onNo) },
      h2(cls := "dialog-title", title),
      if message.nonEmpty then p(message) else emptyNode,
      Option.when(typeFirst.nonEmpty)(
        Field(s"Type “$typeFirst” to confirm", input(typ := "text", autoComplete := "off", controlled(value <-- typed, onInput.mapToValue --> typed)))
      ),
      div(
        cls := "actions",
        button(typ := "button", cls := "button", no, onClick --> { e => answer(dialogOf(e), onNo) }),
        button(typ := "button", cls := (if danger then "button danger" else "button primary"), yes, disabled <-- ready.map(!_), onClick --> { e => answer(dialogOf(e), onYes) }),
      ),
    )

  /** The browser's `confirm()`, in the page's style: `onYes` runs only if the person says yes.
    * For what can't be taken back (sending, signing out); a delete that can be put back offers
    * [[Undo]] instead.
    */
  def confirm(question: String, yes: String = "OK", no: String = "Cancel", danger: Boolean = false, message: String = "", typeFirst: String = "")(onYes: => Unit): Unit =
    val holder = dom.document.createElement("div")
    dom.document.body.appendChild(holder)
    lazy val root: com.raquo.laminar.nodes.RootNode =
      render(holder, apply(question, message, yes, no, danger, onYes = () => { done(); onYes }, onNo = () => done(), typeFirst))
    def done(): Unit = { root.unmount(); holder.remove() }
    val _ = root

  private def dialogOf(e: dom.Event): dom.html.Element =
    e.target.asInstanceOf[dom.Element].closest("dialog").asInstanceOf[dom.html.Element]
