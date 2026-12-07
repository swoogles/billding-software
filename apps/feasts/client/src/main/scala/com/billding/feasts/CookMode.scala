package com.billding.feasts

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** One recipe, full screen, a slide at a time: the ingredients, each step, then the end. The
  * screen stays on, and a swipe or the arrow keys move between slides.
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

    def finish(): Unit =
      Cooking.stop(id)
      Cooking.now.now().find(_.id != id).fold(close())(next => go(Route.Cook(next.id), replace = true))

    div(
      cls := "cook",
      onMountUnmountCallback(_ => { Cooking.start(id, recipe.title); WakeLock.hold() }, _ => WakeLock.release()),
      slide.signal --> (n => Cooking.remember(id, n)),
      windowEvents(_.onKeyDown) --> { e =>
        e.key match
          case "ArrowRight" | " " => e.preventDefault(); forward()
          case "ArrowLeft"        => back()
          case "Escape"           => close()
          case _                  => ()
      },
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
        button(typ := "button", cls := "link", "Close", onClick --> (_ => close())),
        cookingBar(inCookMode = true, current = Some(id)),
        span(cls := "muted small", child.text <-- slide.signal.map(n =>
          if n == 0 then "Ingredients" else if n <= recipe.steps.size then s"Step $n of ${recipe.steps.size}" else "Done"
        )),
      ),
      div(
        cls := "cook-slide",
        child <-- slide.signal.map {
          case 0 =>
            div(
              h1(recipe.title),
              ul(cls := "plain", recipe.ingredients.map(i => li(cls := (if i.onList then "" else "off-list"), Ingredients.format(i)))),
              Main.listonicButton(recipe.ingredients),
            )
          case n if n <= recipe.steps.size =>
            val step = recipe.steps(n - 1)
            val used = recipe.ingredients.filter(i => step.uses.contains(i.id))
            div(
              p(cls := "cook-step", step.text),
              if used.isEmpty then emptyNode else ul(cls := "cook-uses", used.map(i => li(Ingredients.format(i)))),
            )
          case _ =>
            div(
              cls := "cook-done",
              h1("That's it."),
              button(typ := "button", cls := "button primary", onClick --> (_ => finish()),
                child.text <-- Cooking.now.signal.map(l => if l.exists(_.id != id) then "Done, on to the next dish" else "Done cooking")),
              button(typ := "button", cls := "button", "Back to the recipe", onClick --> (_ => close())),
            )
        },
      ),
      navTag(
        cls := "cook-nav",
        button(typ := "button", cls := "button", "← Back", disabled <-- slide.signal.map(_ == 0), onClick --> (_ => back())),
        span(cls := "cook-dots", aria.hidden := true, child.text <-- slide.signal.map(n => s"${n + 1} / $total")),
        button(typ := "button", cls := "button primary", "Next →", disabled <-- slide.signal.map(_ == total - 1), onClick --> (_ => forward())),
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

/** Keeps the screen on while cooking. Browsers drop the lock when the tab is hidden, so it's
  * taken again on return. Without support (or if refused), cooking works as it always did.
  */
object WakeLock:
  private var lock: js.Dynamic | Null = null
  private var wanted                  = false

  private def request(): Unit =
    val wl = dom.window.navigator.asInstanceOf[js.Dynamic].wakeLock
    if wanted && !js.isUndefined(wl) then
      wl.request("screen").asInstanceOf[js.Promise[js.Dynamic]].`then`[Unit](
        (l: js.Dynamic) => { if wanted then lock = l else l.release(); () },
        (_: Any) => (),
      )

  dom.document.addEventListener("visibilitychange", (_: dom.Event) => if dom.document.visibilityState == "visible" then request())

  def hold(): Unit =
    wanted = true
    request()

  def release(): Unit =
    wanted = false
    val l = lock
    lock = null
    if l != null then l.nn.release()
