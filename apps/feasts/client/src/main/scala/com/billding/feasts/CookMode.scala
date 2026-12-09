package com.billding.feasts

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js
import scala.util.Try

/** One recipe, full screen, a slide at a time: the ingredients, each step, then the end. The
  * screen stays on, and a swipe or the arrow keys move between slides. Text grows to fill the
  * screen unless a size was picked; a landscape tablet puts a step's ingredients beside it.
  */
object CookMode:
  import Main.{Route, go, link}

  def apply(id: String, recipe: Recipe): HtmlElement =
    val total = recipe.steps.size + 2
    val slide = Var(Cooking.slideOf(id).min(total - 1).max(0))
    def back(): Unit    = slide.update(n => (n - 1).max(0))
    def forward(): Unit = slide.update(n => (n + 1).min(total - 1))
    def close(): Unit   = go(Route.RecipePage(id))
    var touchFrom: Option[Double] = None

    // The slide's own box doesn't depend on its text size, so sizing to fit can't feed back into
    // the observer.
    val slideBox = div(cls := "cook-slide")
    def fit(): Unit = CookText.fit(slideBox.ref)
    val watchSize = new dom.ResizeObserver((_, _) => fit())

    def finish(): Unit =
      Cooking.stop(id)
      Cooking.now.now().find(_.id != id).fold(close())(next => go(Route.Cook(next.id), replace = true))

    div(
      cls := "cook",
      onMountUnmountCallback(
        _ => { Cooking.start(id, recipe.title); WakeLock.hold(); FullScreen.enterForCooking(); watchSize.observe(slideBox.ref) },
        _ => {
          WakeLock.release()
          watchSize.disconnect()
          // Switching dishes remounts cook mode; only leaving it altogether ends full screen.
          dom.window.setTimeout(() => if !Main.cooking then FullScreen.leaveCooking(), 0)
        },
      ),
      CookText.chosen.signal --> (_ => fit()),
      slide.signal --> (n => Cooking.remember(id, n)),
      windowEvents(_.onKeyDown) --> { e =>
        e.key match
          case "ArrowRight" | " " => e.preventDefault(); forward()
          case "ArrowLeft"        => back()
          case "Escape"           => close()
          case _                  => ()
      },
      // Taps let a refused screen lock try again.
      onClick --> (_ => WakeLock.nudge()),
      onTouchEnd --> (_ => WakeLock.nudge()),
      onTouchStart --> (e => touchFrom = Some(e.changedTouches(0).clientX)),
      onTouchEnd --> { e =>
        touchFrom.foreach { from =>
          val dx = e.changedTouches(0).clientX - from
          if dx <= -50 then forward() else if dx >= 50 then back()
        }
        touchFrom = None
      },
      headerTag(
        cls := "cook-bar",
        div(
          cls := "cook-left",
          button(typ := "button", cls := "link", "Close", onClick --> (_ => close())),
          FullScreen.button("link"),
        ),
        cookingBar(inCookMode = true, current = Some(id)),
        CookText.controls(),
        child <-- WakeLock.state.signal.map {
          case WakeLock.State.Failed(why) =>
            span(cls := "cook-wake", title := why, "Screen may go dark. Tap to keep it on.")
          case _ => emptyNode
        },
        span(cls := "muted small cook-count", child.text <-- slide.signal.map(n =>
          if n == 0 then "Ingredients" else if n <= recipe.steps.size then s"Step $n of ${recipe.steps.size}" else "Done"
        )),
      ),
      slideBox.amend(
        child <-- slide.signal.map {
          case 0 =>
            div(
              cls := "cook-ingredients",
              onMountCallback(_ => fit()),
              h1(recipe.title),
              ul(cls := "plain", recipe.ingredients.map(i => li(cls := (if i.onList then "" else "off-list"), Ingredients.format(i)))),
              Main.listonicButton(recipe.ingredients),
            )
          case n if n <= recipe.steps.size =>
            val step = recipe.steps(n - 1)
            val used = recipe.ingredients.filter(i => step.uses.contains(i.id))
            div(
              cls := (if used.isEmpty then "cook-card" else "cook-card with-uses"),
              onMountCallback(_ => fit()),
              p(cls := "cook-step", step.text),
              if used.isEmpty then emptyNode else ul(cls := "cook-uses", used.map(i => li(Ingredients.format(i)))),
            )
          case _ =>
            div(
              cls := "cook-done",
              onMountCallback(_ => fit()),
              h1("That's it."),
              button(typ := "button", cls := "button primary", onClick --> (_ => finish()),
                child.text <-- Cooking.now.signal.map(l => if l.exists(_.id != id) then "Done, on to the next dish" else "Done cooking")),
              button(typ := "button", cls := "button", "Back to the recipe", onClick --> (_ => close())),
            )
        },
      ),
      navTag(
        cls := "cook-nav",
        button(typ := "button", cls := "button cook-back", "← Back", disabled <-- slide.signal.map(_ == 0), onClick --> (_ => back())),
        span(cls := "cook-dots", aria.hidden := true, child.text <-- slide.signal.map(n => s"${n + 1} / $total")),
        button(typ := "button", cls := "button primary cook-next", "Next →", disabled <-- slide.signal.map(_ == total - 1), onClick --> (_ => forward())),
      ),
    )

  /** The dishes on the go, one tap from anywhere. In cook mode it shows only with two or more,
    * the current one marked, and switching doesn't pile up history.
    */
  def cookingBar(inCookMode: Boolean, current: Option[String] = None): Node =
    div(
      child <-- Cooking.now.signal.map { list =>
        if list.isEmpty || (inCookMode && list.size < 2) then emptyNode
        else
          navTag(
            cls := "cooking-bar", aria.label := "Cooking now",
            if inCookMode then emptyNode else span(cls := "cooking-label", "Cooking"),
            ul(list.map { d =>
              val here = current.contains(d.id)
              li(
                cls := "cooking-chip",
                if here then aria.current := "page" else emptyMod,
                if here then onMountCallback(ctx => ctx.thisNode.ref.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(inline = "nearest", block = "nearest"))) else emptyMod,
                a(
                  href := Main.urlOf(Route.Cook(d.id)),
                  onClick.preventDefault --> (_ => go(Route.Cook(d.id), replace = inCookMode)),
                  if d.title.isEmpty then "Untitled" else d.title,
                ),
                if inCookMode then emptyNode
                else button(typ := "button", aria.label := s"Stop cooking ${d.title}", "✕", onClick --> (_ => Cooking.stop(d.id))),
              )
            }),
          )
      }
    )

/** How big cook mode's text is: `None` grows it to fill the screen, `Some(rem)` is a size picked
  * with the slider or A− / A+. Kept on this device, since it's about this screen and these eyes.
  */
object CookText:
  private val Key = "ff-cook-text"
  val Min         = 0.9
  val Max         = 3.0
  private val Step = 0.15

  val chosen: Var[Option[Double]] =
    Var(Try(Option(dom.window.localStorage.getItem(Key))).toOption.flatten.flatMap(_.toDoubleOption).map(clamp))

  /** What's showing now, fitted or picked, so the slider and A− / A+ start from there. */
  val shown: Var[Double] = Var(chosen.now().getOrElse(1.0))

  private def clamp(v: Double) = v.max(Min).min(Max)

  def pick(v: Option[Double]): Unit =
    chosen.set(v.map(clamp))
    Try(v.fold(dom.window.localStorage.removeItem(Key))(x => dom.window.localStorage.setItem(Key, clamp(x).toString)))

  /** Sizes the slide's text: the picked size, or the largest that fits without scrolling. A slide
    * too long to fit even at the smallest size scrolls, as it always did.
    */
  def fit(slide: dom.HTMLElement): Unit =
    def at(v: Double) = slide.style.fontSize = s"${v}rem"
    def fits          = slide.scrollHeight <= slide.clientHeight + 1 && slide.scrollWidth <= slide.clientWidth + 1
    val size = chosen.now() match
      case Some(v) => v
      case None    =>
        var (lo, hi) = (Min, Max)
        at(lo)
        if fits then
          for _ <- 1 to 9 do
            val mid = (lo + hi) / 2
            at(mid)
            if fits then lo = mid else hi = mid
        lo
    at(size)
    shown.set(size)

  def controls(): HtmlElement =
    def nudge(by: Double) = pick(Some(shown.now() + by))
    div(
      cls := "cook-text", role := "group", aria.label := "Text size",
      button(typ := "button", cls := "text-step", aria.label := "Smaller text", "A−", onClick --> (_ => nudge(-Step))),
      input(
        typ := "range", cls := "text-slider", aria.label := "Text size",
        minAttr := Min.toString, maxAttr := Max.toString, stepAttr := "0.05",
        controlled(value <-- shown.signal.map(_.toString), onInput.mapToValue --> (v => v.toDoubleOption.foreach(x => pick(Some(x))))),
      ),
      button(typ := "button", cls := "text-step big", aria.label := "Bigger text", "A+", onClick --> (_ => nudge(Step))),
      button(
        typ := "button", cls := "text-fit",
        aria.pressed <-- chosen.signal.map(c => if c.isEmpty then "true" else "false"),
        "Fit", onClick --> (_ => pick(None)),
      ),
    )

/** Keeps the screen on while cooking. The browser's wake lock when it has one; otherwise (older
  * iPads, and Home Screen apps before iPadOS 18.4) a tiny silent video playing on a loop, which
  * the device treats as something being watched. Either can be refused until someone taps, and
  * the lock is dropped whenever the app is hidden, so a tap or coming back to the app asks again.
  * If nothing works, cook mode says so instead of the screen quietly going dark.
  */
object WakeLock:
  enum State:
    case Off, Locked, Video
    case Failed(why: String)

  val state: Var[State] = Var(State.Off)

  private var lock: js.Dynamic | Null = null
  private var wanted                  = false
  private var asking                  = false

  // 16×16 black, 4 seconds, no sound: H.264 for Safari, WebM for browsers without it.
  private val BlankWebm = "data:video/webm;base64,GkXfo59ChoEBQveBAULygQRC84EIQoKEd2VibUKHgQJChYECGFOAZwEAAAAAAAKAEU2bdLpNu4tTq4QVSalmU6yBoU27i1OrhBZUrmtTrIHWTbuMU6uEElTDZ1OsggEcTbuMU6uEHFO7a1OsggJq7AEAAAAAAABZAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAVSalmsCrXsYMPQkBNgIxMYXZmNjEuMS4xMDBXQYxMYXZmNjEuMS4xMDBEiYhAr0AAAAAAABZUrmvBrgEAAAAAAAA414EBc8WIxBbVFwGybfGcgQAitZyDdW5kiIEAhoVWX1ZQOIOBASPjg4QdzWUA4ImwgRC6gRCagQISVMNn+nNzn2PAgGfImUWjh0VOQ09ERVJEh4xMYXZmNjEuMS4xMDBzc9VjwItjxYjEFtUXAbJt8WfIoEWjh0VOQ09ERVJEh5NMYXZjNjEuMy4xMDAgbGlidnB4Z8ihRaOIRFVSQVRJT05Eh5MwMDowMDowNC4wMDAwMDAwMDAAH0O2dUDJ54EAo6OBAACAEAIAnQEqEAAQAABHCIWFiIWEiAICAAwNYAD+/6tQgKOVgQH0ALEBAAEQEAAYABhYL/QACAAAo5WBA+gAsQEAARAQABgAGFgv9AAIAACjlYEF3ACxAQABEBAAGAAYWC/0AAgAAKOVgQfQALEBAAEQEAAYABhYL/QACAAAo5WBCcQAsQEAARAQABgAGFgv9AAIAACjlYELuACxAQABEBAAGAAYWC/0AAgAAKOVgQ2sALEBAAEQEBRgAGFgv9AAIAAAHFO7a5G7j7OBALeK94EB8YIBm/CBAw=="
  private val Blank     = "data:video/mp4;base64,AAAAIGZ0eXBpc29tAAACAGlzb21pc28yYXZjMW1wNDEAAANCbW9vdgAAAGxtdmhkAAAAAAAAAAAAAAAAAAAD6AAAD6AAAQAAAQAAAAAAAAAAAAAAAAEAAAAAAAAAAAAAAAAAAAABAAAAAAAAAAAAAAAAAABAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAgAAAm10cmFrAAAAXHRraGQAAAADAAAAAAAAAAAAAAABAAAAAAAAD6AAAAAAAAAAAAAAAAAAAAAAAAEAAAAAAAAAAAAAAAAAAAABAAAAAAAAAAAAAAAAAABAAAAAABAAAAAQAAAAAAAkZWR0cwAAABxlbHN0AAAAAAAAAAEAAA+gAAAAAAABAAAAAAHlbWRpYQAAACBtZGhkAAAAAAAAAAAAAAAAAABAAAABAABVxAAAAAAALWhkbHIAAAAAAAAAAHZpZGUAAAAAAAAAAAAAAABWaWRlb0hhbmRsZXIAAAABkG1pbmYAAAAUdm1oZAAAAAEAAAAAAAAAAAAAACRkaW5mAAAAHGRyZWYAAAAAAAAAAQAAAAx1cmwgAAAAAQAAAVBzdGJsAAAAuHN0c2QAAAAAAAAAAQAAAKhhdmMxAAAAAAAAAAEAAAAAAAAAAAAAAAAAAAAAABAAEABIAAAASAAAAAAAAAABFExhdmM2MS4zLjEwMCBsaWJ4MjY0AAAAAAAAAAAAAAAAGP//AAAALmF2Y0MBQsAe/+EAFmdCwB7ZHsBEAAADAAQAAAMAEDxYuSABAAVoy4PEyAAAABBwYXNwAAAAAQAAAAEAAAAUYnRydAAAAAAAAAWiAAAFogAAABhzdHRzAAAAAAAAAAEAAAAIAAAgAAAAABRzdHNzAAAAAAAAAAEAAAABAAAAHHN0c2MAAAAAAAAAAQAAAAEAAAAIAAAAAQAAADRzdHN6AAAAAAAAAAAAAAAIAAACiQAAAAsAAAALAAAACgAAAAoAAAAKAAAACgAAAAoAAAAUc3RjbwAAAAAAAAABAAADcgAAAGF1ZHRhAAAAWW1ldGEAAAAAAAAAIWhkbHIAAAAAAAAAAG1kaXJhcHBsAAAAAAAAAAAAAAAALGlsc3QAAAAkqXRvbwAAABxkYXRhAAAAAQAAAABMYXZmNjEuMS4xMDAAAAAIZnJlZQAAAtltZGF0AAACcgYF//9u3EXpvebZSLeWLNgg2SPu73gyNjQgLSBjb3JlIDE2NCByMzEwOCAzMWUxOWY5IC0gSC4yNjQvTVBFRy00IEFWQyBjb2RlYyAtIENvcHlsZWZ0IDIwMDMtMjAyMyAtIGh0dHA6Ly93d3cudmlkZW9sYW4ub3JnL3gyNjQuaHRtbCAtIG9wdGlvbnM6IGNhYmFjPTAgcmVmPTMgZGVibG9jaz0xOi0zOi0zIGFuYWx5c2U9MHgxOjB4MTExIG1lPWhleCBzdWJtZT03IHBzeT0xIHBzeV9yZD0yLjAwOjAuNzAgbWl4ZWRfcmVmPTEgbWVfcmFuZ2U9MTYgY2hyb21hX21lPTEgdHJlbGxpcz0xIDh4OGRjdD0wIGNxbT0wIGRlYWR6b25lPTIxLDExIGZhc3RfcHNraXA9MSBjaHJvbWFfcXBfb2Zmc2V0PS00IHRocmVhZHM9MSBsb29rYWhlYWRfdGhyZWFkcz0xIHNsaWNlZF90aHJlYWRzPTAgbnI9MCBkZWNpbWF0ZT0xIGludGVybGFjZWQ9MCBibHVyYXlfY29tcGF0PTAgY29uc3RyYWluZWRfaW50cmE9MCBiZnJhbWVzPTAgd2VpZ2h0cD0wIGtleWludD0yNTAga2V5aW50X21pbj0yIHNjZW5lY3V0PTQwIGludHJhX3JlZnJlc2g9MCByY19sb29rYWhlYWQ9NDAgcmM9Y3JmIG1idHJlZT0xIGNyZj0yMy4wIHFjb21wPTAuNjAgcXBtaW49MCBxcG1heD02OSBxcHN0ZXA9NCBpcF9yYXRpbz0xLjQwIGFxPTE6MS4yMACAAAAAD2WIhAXzn///D0UAAVefgAAAAAdBmjgL5zqAAAAAB0GaVAL5zqAAAAAGQZpgF851AAAABkGagBfOdQAAAAZBmqAXznUAAAAGQZrAF851AAAABkGa4BXOdQ=="

  private lazy val video: dom.HTMLVideoElement =
    val v = dom.document.createElement("video").asInstanceOf[dom.HTMLVideoElement]
    v.muted = true
    v.loop = true
    v.setAttribute("muted", "")
    v.setAttribute("playsinline", "")
    v.setAttribute("aria-hidden", "true")
    v.setAttribute("style", "position:fixed;width:1px;height:1px;opacity:0;pointer-events:none;bottom:0;left:0")
    for (src, kind) <- List(Blank -> "video/mp4", BlankWebm -> "video/webm") do
      val source = dom.document.createElement("source")
      source.setAttribute("src", src)
      source.setAttribute("type", kind)
      v.appendChild(source)
    dom.document.body.appendChild(v)
    v

  private def visible = dom.document.visibilityState == "visible"

  private def failed(stage: String, e: Any): Unit =
    val why = e match
      case err: js.Error => s"${err.name}: ${err.message}"
      case other         => String.valueOf(other)
    dom.console.warn(s"wake lock: $stage failed: $why")
    if wanted && lock == null then state.set(State.Failed(why))

  private def playVideo(): Unit =
    video.play().asInstanceOf[js.Promise[Unit]].`then`[Unit](
      (_: Unit) => if wanted && lock == null then state.set(State.Video) else video.pause(),
      (e: Any) => failed("video fallback", e),
    )

  private def request(): Unit =
    if wanted && lock == null && !asking && visible then
      val wl = dom.window.navigator.asInstanceOf[js.Dynamic].wakeLock
      if js.isUndefined(wl) then playVideo()
      else
        asking = true
        wl.request("screen").asInstanceOf[js.Promise[js.Dynamic]].`then`[Unit](
          (l: js.Dynamic) => {
            asking = false
            if !wanted then l.release()
            else
              lock = l
              state.set(State.Locked)
              video.pause()
              // Dropped by the browser (hidden, low battery): ask again if we still can.
              l.addEventListener("release", (_: dom.Event) => {
                if lock == l then lock = null
                if wanted then { state.set(State.Off); request() }
              })
            ()
          },
          (e: Any) => { asking = false; failed("wake lock", e); playVideo() },
        )

  dom.document.addEventListener("visibilitychange", (_: dom.Event) => if visible then request())

  def hold(): Unit =
    wanted = true
    request()

  /** A tap counts as permission where the first ask was refused. */
  def nudge(): Unit = if wanted && lock == null && state.now() != State.Video then request()

  def release(): Unit =
    wanted = false
    val l = lock
    lock = null
    state.set(State.Off)
    if l != null then l.nn.release()
    video.pause()
