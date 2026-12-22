package com.billding.feasts

import com.billding.cookbook.Ingredients
import com.billding.platform.client.{Burst, FullScreen, KeepAwake, Scroll, Storage}

import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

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
      cls := tw"fixed inset-0 flex flex-col overscroll-contain bg-(--bg) px-4 pt-(--safe-top) pb-[calc(0.75rem+var(--safe-bottom))]",
      onMountUnmountCallback(
        _ => { Cooking.start(id, recipe.title); KeepAwake.hold(); FullScreen.enter(); watchSize.observe(slideBox.ref) },
        _ => {
          KeepAwake.release()
          watchSize.disconnect()
          // Switching dishes remounts cook mode; only leaving it altogether ends full screen.
          dom.window.setTimeout(() => if !Main.cooking then FullScreen.leave(), 0)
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
      onClick --> (_ => KeepAwake.nudge()),
      onTouchEnd --> (_ => KeepAwake.nudge()),
      onTouchStart --> (e => touchFrom = Some(e.changedTouches(0).clientX)),
      onTouchEnd --> { e =>
        touchFrom.foreach { from =>
          val dx = e.changedTouches(0).clientX - from
          if dx <= -50 then forward() else if dx >= 50 then back()
        }
        touchFrom = None
      },
      headerTag(
        cls := tw"flex flex-none flex-wrap items-center justify-between gap-x-4 gap-y-2 py-2",
        div(
          cls := tw"flex items-center gap-5",
          button(typ := "button", cls := "text-button", "Close", onClick --> (_ => close())),
          FullScreen.button("text-button"),
        ),
        cookingBar(inCookMode = true, current = Some(id)),
        CookText.controls(),
        child <-- KeepAwake.state.signal.map {
          case KeepAwake.State.Failed(why) =>
            span(cls := "hint", cls := tw"basis-full order-4 text-center", title := why, "Screen may go dark. Tap to keep it on.")
          case _ => emptyNode
        },
        span(cls := "muted cook-count", cls := tw"text-sm", child.text <-- slide.signal.map(n =>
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
              ul(cls := "list", recipe.ingredients.map(i => li(cls := tw"border-0 border-b border-(--line)", cls := (if i.onList then "" else "muted"), Ingredients.format(i)))),
            )
          case n if n <= recipe.steps.size =>
            val step = recipe.steps(n - 1)
            val used = recipe.ingredients.filter(i => step.uses.contains(i.id))
            div(
              cls := (if used.isEmpty then "cook-card" else "cook-card with-uses"),
              onMountCallback(_ => fit()),
              p(cls := "cook-step", step.text),
              if used.isEmpty then emptyNode else ul(cls := "list cook-uses", used.map(i => li(Ingredients.format(i)))),
            )
          case _ =>
            div(
              cls := tw"flex flex-col items-center gap-4 text-center",
              onMountCallback(_ => fit()),
              h1("That's it."),
              button(typ := "button", cls := "button primary", inContext(b => onClick --> { _ => Burst.at(b.ref); finish() }),
                child.text <-- Cooking.now.signal.map(l => if l.exists(_.id != id) then "Done, on to the next dish" else "Done cooking")),
              button(typ := "button", cls := "button", "Back to the recipe", onClick --> (_ => close())),
            )
        },
      ),
      navTag(
        cls := tw"grid flex-none grid-cols-[1fr_auto_1fr] items-center gap-4 pt-2",
        button(typ := "button", cls := "button cook-back", "← Back", disabled <-- slide.signal.map(_ == 0), onClick --> (_ => back())),
        span(cls := "muted cook-dots", cls := tw"min-w-14 text-center tabular-nums", aria.hidden := true, child.text <-- slide.signal.map(n => s"${n + 1} / $total")),
        button(typ := "button", cls := "button primary cook-next", "Next →", disabled <-- slide.signal.map(_ == total - 1), onClick --> (_ => forward())),
      ),
    )

  /** The dishes on the go, one tap from anywhere. In cook mode it shows only with two or more,
    * the current one marked, and switching doesn't pile up history.
    */
  def cookingBar(inCookMode: Boolean, current: Option[String] = None): Node =
    div(
      cls := tw"basis-full order-3 min-w-0 empty:hidden",
      child <-- Cooking.now.signal.map { list =>
        if list.isEmpty || (inCookMode && list.size < 2) then emptyNode
        else
          navTag(
            cls := tw"flex items-center gap-2", aria.label := "Cooking now",
            if inCookMode then emptyNode else span(cls := "muted", cls := tw"flex-none text-sm font-semibold", "Cooking"),
            ul(cls := tw"flex gap-2 m-0 p-0 list-none min-w-0 overflow-x-auto scrollbar-none", list.map { d =>
              val here = current.contains(d.id)
              li(
                cls := "chip", cls := tw"min-w-24 min-h-9",
                if here then aria.current := "page" else emptyMod,
                if here then onMountCallback(ctx => Scroll.near(ctx.thisNode.ref)) else emptyMod,
                a(
                  cls := tw"block truncate no-underline text-inherit!",
                  href := Main.urlOf(Route.Cook(d.id)),
                  onClick.preventDefault --> (_ => go(Route.Cook(d.id), replace = inCookMode)),
                  if d.title.isEmpty then "Untitled" else d.title,
                ),
                if inCookMode then emptyNode
                else button(typ := "button", cls := tw"size-9 -mr-3 flex-none p-0 border-0 bg-transparent text-inherit cursor-pointer", aria.label := s"Stop cooking ${d.title}", "✕", onClick --> (_ => Cooking.stop(d.id))),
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
    Var(Storage.get(Key).flatMap(_.toDoubleOption).map(clamp))

  /** What's showing now, fitted or picked, so the slider and A− / A+ start from there. */
  val shown: Var[Double] = Var(chosen.now().getOrElse(1.0))

  private def clamp(v: Double) = v.max(Min).min(Max)

  def pick(v: Option[Double]): Unit =
    chosen.set(v.map(clamp))
    Storage.put(Key, v.map(x => clamp(x).toString))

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
      cls := tw"ml-auto flex items-center gap-1", role := "group", aria.label := "Text size",
      button(typ := "button", cls := "chip", cls := tw"min-h-11", aria.label := "Smaller text", "A−", onClick --> (_ => nudge(-Step))),
      input(
        typ := "range", cls := tw"w-40 accent-(--accent) max-sm:hidden", aria.label := "Text size",
        minAttr := Min.toString, maxAttr := Max.toString, stepAttr := "0.05",
        controlled(value <-- shown.signal.map(_.toString), onInput.mapToValue --> (v => v.toDoubleOption.foreach(x => pick(Some(x))))),
      ),
      button(typ := "button", cls := "chip", cls := tw"min-h-11 text-lg!", aria.label := "Bigger text", "A+", onClick --> (_ => nudge(Step))),
      button(
        typ := "button", cls := "chip", cls := tw"min-h-11",
        aria.pressed <-- chosen.signal.map(c => if c.isEmpty then "true" else "false"),
        "Fit", onClick --> (_ => pick(None)),
      ),
    )
