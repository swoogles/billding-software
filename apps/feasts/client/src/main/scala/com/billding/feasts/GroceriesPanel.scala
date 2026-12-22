package com.billding.feasts

import com.jamesward.tailwind4s.tw
import com.billding.platform.text.*
import com.billding.cookbook.Ingredients
import com.billding.platform.client.{Alert, Burst, Button, Http, Router, Toast, Toggle, Undo}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global

/** A recipe's groceries, onto the List app's Groceries. One `Toggle` per ingredient, each starting
  * from its `onList` flag (for this add only), then "Add N to Groceries". Once there: "On
  * Groceries ✓" (a link to List) and "Remove <Title>'s items", which happens at once with Undo.
  */
object GroceriesPanel:
  private enum State:
    case Checking
    case Choosing
    case Added(items: Int)

  /** List, at the same domain as this page: feasts.family.x → list.family.x. */
  private def listUrl: String =
    val loc = dom.window.location
    s"${loc.protocol}//${loc.host.replaceFirst("^feasts\\.", "list.")}/"

  private def path(id: String) = s"/api/recipes/${Router.encode(id)}/groceries"

  /** Why a swipe added nothing. */
  val said = Toast(3000)

  /** What's usually bought for `r`, onto Groceries in one go (a swipe on its card), unless it has
    * something there already, which may have been picked by hand. `from` is what bursts.
    */
  def addUsual(r: Recipe, from: dom.Element)(problem: String => Unit): Unit =
    val usual = r.ingredients.filter(i => i.onList && Ingredients.forGroceries(i).nonEmpty).map(_.id)
    if usual.isEmpty then said.show(s"Nothing in ${r.title} is marked for Groceries.")
    else
      Http.get[GroceryStatus](path(r.id)).foreach {
        case Left(e)                 => problem(e)
        case Right(s) if s.items > 0 => said.show(s"${r.title} is already on Groceries.")
        case Right(_) =>
          Http.post[GroceryStatus](path(r.id), AddGroceries(usual).toJson).foreach {
            case Left(e) => problem(e)
            case Right(s) =>
              Burst.at(from)
              Undo.offer(s"${Phrase.count(s.items, "item")} for ${r.title} on Groceries")(
                Http.delete[GroceryStatus](path(r.id)).foreach(_.left.foreach(problem))
              )
          }
      }

  def apply(r: Recipe): HtmlElement =
    val usable  = r.ingredients.filter(i => Ingredients.forGroceries(i).nonEmpty)
    val chosen  = Var(usable.filter(_.onList).map(_.id).toSet)
    val state   = Var(State.Checking)
    val busy    = Var(false)
    val problem = Var(Option.empty[String])

    def shown(result: Either[String, GroceryStatus]): Unit =
      busy.set(false)
      result match
        case Right(s) => problem.set(None); state.set(if s.items > 0 then State.Added(s.items) else State.Choosing)
        case Left(e)  => problem.set(Some(e))

    def add(from: dom.Element): Unit =
      busy.set(true)
      Http.post[GroceryStatus](path(r.id), AddGroceries(usable.map(_.id).filter(chosen.now())).toJson).foreach { result =>
        if result.isRight then Burst.at(from) // before `shown` takes the button away
        shown(result)
      }

    def remove(): Unit =
      busy.set(true)
      Http.delete[GroceryStatus](path(r.id)).foreach { result =>
        shown(result)
        result.foreach(_.removal.foreach(id =>
          Undo.offer(s"${r.title}'s items removed")(
            Http.post[GroceryStatus](s"/api/groceries/undo/${Router.encode(id)}", "").foreach(shown)
          )
        ))
      }

    if usable.isEmpty then div()
    else
      div(
        cls := tw"scroll-mt-16", idAttr := "groceries",
        onMountCallback { ctx =>
          // Offline or List not reachable: the toggles still show, and Add says what went wrong.
          Http.get[GroceryStatus](path(r.id)).foreach {
            case Right(s) => shown(Right(s))
            case Left(_)  => state.set(State.Choosing)
          }
          if dom.window.location.hash == "#groceries" then
            dom.window.requestAnimationFrame(_ => ctx.thisNode.ref.scrollIntoView(false))
        },
        h2("Groceries"),
        child <-- state.signal.map {
          case State.Checking => p(cls := "muted", "Checking Groceries…")
          case State.Added(n) =>
            div(
              p(
                cls := "groceries-on",
                a(href := listUrl, "On Groceries ✓"),
                span(cls := "muted", s" · ${Phrase.count(n, "item")}"),
              ),
              div(
                cls := tw"flex flex-wrap gap-x-5 gap-y-1",
                Button.quiet(s"Remove ${r.title}'s items", disabled <-- busy.signal, onClick --> (_ => remove())),
                Button.quiet("Change what's added", onClick --> (_ => state.set(State.Choosing))),
              ),
            )
          case State.Choosing =>
            div(
              div(
                cls := tw"flex flex-col mb-4",
                usable.map(i =>
                  Toggle(
                    Ingredients.format(i.copy(prep = None)),
                    chosen.signal.map(_.contains(i.id)),
                    on => chosen.update(s => if on then s + i.id else s - i.id),
                  )
                ),
              ),
              Button.primary(
                cls := tw"w-full",
                disabled <-- chosen.signal.combineWith(busy.signal).map((c, b) => c.isEmpty || b),
                child.text <-- chosen.signal.map(c => s"Add ${c.size} to Groceries"),
                inContext(b => onClick --> (_ => add(b.ref))),
              ),
            )
        },
        Alert.of(problem),
      )
