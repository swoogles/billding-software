package com.billding.feasts

import com.jamesward.tailwind4s.tw
import com.billding.cookbook.{Ingredient, Ingredients, Units, Amounts}
import com.billding.platform.client.{Alert, FootBar}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

/** Adding or editing a recipe. Rows are keyed by id, so typing in one never disturbs another. */
object RecipeForm:

  /** A ✕ in the corner of what it removes. */
  val RemoveCorner: String = tw"absolute top-0 right-0 size-9 p-0 border-0 rounded-bl-lg bg-transparent text-(--muted) cursor-pointer"

  def newId(): String = scala.util.Random.alphanumeric.take(12).mkString

  def draftOf(r: Recipe): RecipeDraft = RecipeDraft(r.title, r.servings, r.ingredients, r.steps, r.notes, r.sourceUrl, r.tags)

  /** `start` is the recipe being edited, an import, or empty. `save` sends the draft and reports an
    * error, if any. `importInstead` goes back to the import screen; `warnings` say what an import
    * couldn't read.
    */
  def apply(
    start: RecipeDraft,
    editing: Boolean,
    online: Signal[Boolean],
    save: (RecipeDraft, Option[String] => Unit) => Unit,
    cancel: () => Unit,
    warnings: Option[List[String]] = None,
    importInstead: Option[() => Unit] = None,
  ): HtmlElement =
    val title       = Var(start.title)
    val servings    = Var(start.servings.fold("")(_.toString))
    val ingredients = Var(start.ingredients)
    val stepsText   = Var(Forms.stepsText(start.steps))
    val steps       = Var(start.steps)
    val notes       = Var(start.notes.getOrElse(""))
    val sourceUrl   = Var(start.sourceUrl.getOrElse(""))
    val tags        = Var(start.tags.mkString(", "))
    val saving      = Var(false)
    val error       = Var(Option.empty[String])

    val parsedSteps = stepsText.signal.combineWith(steps.signal).map((text, kept) => Forms.steps(text, kept, newId))

    def draft = RecipeDraft(
      title = title.now(),
      servings = servings.now().trim.toIntOption,
      ingredients = ingredients.now(),
      steps = Forms.steps(stepsText.now(), steps.now(), newId),
      notes = Some(notes.now()),
      sourceUrl = Some(sourceUrl.now()),
      tags = Forms.tags(tags.now()),
    ).tidy

    def submit(): Unit =
      draft.valid match
        case Left(problem) => error.set(Some(problem))
        case Right(_) if !dom.window.navigator.onLine =>
          error.set(Some("No signal. Saving needs a connection; your changes stay here until then."))
        case Right(d) =>
          saving.set(true)
          error.set(None)
          save(d, problem => { saving.set(false); error.set(problem) })

    def field(label: String, hint: Option[String], control: HtmlElement) =
      com.raquo.laminar.api.L.label(cls := "field", label, hint.fold(emptyNode)(h => span(cls := "hint", cls := tw"font-normal", " ", h)), span(cls := tw"block mt-1", control))

    div(
      h1(if editing then "Edit recipe" else "New recipe"),
      form(
        onSubmit.preventDefault --> (_ => submit()),
        warnings.fold(emptyNode)(ws =>
          Alert(div(
            strong("Imported. Check it against the original, then save."),
            if ws.isEmpty then emptyNode else ul(cls := tw"m-0 mt-2 pl-5", ws.map(w => li(w))),
          ))
        ),
        importInstead.filter(_ => warnings.isEmpty).fold(emptyNode)(back =>
          button(typ := "button", cls := "text-button", cls := tw"self-start", "Import from a link or photos instead", onClick --> { _ =>
            val started = title.now().nonEmpty || ingredients.now().nonEmpty || stepsText.now().trim.nonEmpty || notes.now().nonEmpty
            if !started then back()
            else com.billding.platform.client.Dialog.confirm("Leave what you've typed?", yes = "Leave it", no = "Keep editing", danger = true)(back())
          })
        ),
        field("Title", None, input(controlled(value <-- title, onInput.mapToValue --> title), autoCapitalize := "words")),
        field("Servings", None, input(controlled(value <-- servings, onInput.mapToValue --> servings), inputMode := "numeric", pattern := "[0-9]*")),
        ingredientEditor(ingredients),
        child <-- ingredients.signal.map { list =>
          val onList = list.filter(i => i.onList && i.name.trim.nonEmpty)
          if onList.nonEmpty then
            div(cls := "card hint", strong("Goes to Groceries"), ul(cls := "list", onList.map(i => li(Ingredients.forGroceries(i)))))
          else if list.nonEmpty then p(cls := "hint", "Nothing is checked, so nothing goes to Groceries.")
          else emptyNode
        },
        field("Steps", Some("blank line between steps"), textArea(controlled(value <-- stepsText, onInput.mapToValue --> stepsText), rows := 7)),
        child <-- parsedSteps.combineWith(ingredients.signal).map((ss, is) => stepClaims(ss, is, steps)),
        field("Notes", None, textArea(controlled(value <-- notes, onInput.mapToValue --> notes), rows := 3)),
        field("Source URL", None, input(controlled(value <-- sourceUrl, onInput.mapToValue --> sourceUrl), inputMode := "url", autoCapitalize := "none", htmlAttr("autocorrect", com.raquo.laminar.codecs.StringAsIsCodec) := "off")),
        field("Tags", Some("comma separated"), input(controlled(value <-- tags, onInput.mapToValue --> tags), autoCapitalize := "none", placeholder := "dinner, slow-cooker")),
        child.maybe <-- online.map(on => Option.unless(on)(p(cls := "hint", "No signal right now. You can keep typing; saving waits for a connection."))),
        // Save stays in reach no matter how long the form gets.
        FootBar(
          cls := tw"flex-wrap",
          div(cls := tw"basis-full empty:hidden", Alert.of(error)),
          button(typ := "button", cls := "button", "Cancel", onClick --> (_ => cancel())),
          button(typ := "submit", cls := "button primary", cls := tw"flex-1", disabled <-- saving, child.text <-- saving.signal.map(if _ then "Saving…" else "Save recipe")),
        ),
      ),
    )

  // ---- Ingredients ----

  private def ingredientEditor(items: Var[List[Ingredient]]): HtmlElement =
    val paste   = Var("")
    val pasting = Var(false)
    val preview = paste.signal.map(Forms.ingredientLines(_, newId))

    def update(id: String)(f: Ingredient => Ingredient): Unit = items.update(_.map(i => if i.id == id then f(i) else i))

    def row(id: String, initial: Ingredient, item: Signal[Ingredient]): HtmlElement =
      // What's typed in the amount box, kept while typing so "1 1/" isn't reformatted underfoot.
      val amountDraft = Var(Option.empty[String])
      li(
        cls := "card", cls := tw"relative flex flex-col gap-2 p-2! pr-9!",
        button(typ := "button", cls := RemoveCorner, aria.label <-- item.map(i => s"Remove ${if i.name.isEmpty then "ingredient" else i.name}"), "✕",
          onClick --> (_ => items.update(_.filterNot(_.id == id)))),
        div(
          cls := tw"flex items-center gap-2",
          input(
            cls := tw"w-16! flex-none px-2! text-center", inputMode := "decimal", placeholder := "1½", aria.label := "Amount",
            value <-- amountDraft.signal.combineWith(item.map(_.amount)).map((d, a) => d.getOrElse(Amounts.format(a))),
            onInput.mapToValue --> { v => amountDraft.set(Some(v)); update(id)(_.copy(amount = Amounts.parse(v))) },
            onBlur --> (_ => amountDraft.set(None)),
          ),
          select(
            cls := tw"w-25! flex-none px-2!", aria.label := "Unit",
            option(value := "", "—"),
            Units.all.map(u => option(value := u, u)),
            value <-- item.map(_.unit.getOrElse("")),
            onChange.mapToValue --> (u => update(id)(_.copy(unit = Option(u).filter(_.nonEmpty)))),
          ),
          input(
            cls := tw"min-w-0 flex-1 px-2!", placeholder := "yellow onion", autoCapitalize := "none", aria.label := "Ingredient",
            controlled(value <-- item.map(_.name), onInput.mapToValue --> (v => update(id)(_.copy(name = v)))),
          ),
        ),
        div(
          cls := tw"flex items-center gap-2",
          label(
            cls := "check muted", title := "Put this on the grocery list",
            input(typ := "checkbox", checked <-- item.map(_.onList), onInput.mapToChecked --> (on => update(id)(_.copy(onList = on)))),
            "List",
          ),
          input(
            cls := tw"min-w-0 flex-1 px-2!", placeholder := "finely diced", autoCapitalize := "none", aria.label := "Preparation",
            controlled(value <-- item.map(_.prep.getOrElse("")), onInput.mapToValue --> (v => update(id)(_.copy(prep = Option(v).filter(_.nonEmpty))))),
          ),
        ),
      )

    sectionTag(
      div(
        cls := tw"flex items-baseline justify-between",
        h2("Ingredients"),
        button(typ := "button", cls := "text-button", child.text <-- pasting.signal.map(if _ then "Close paste" else "Paste a list"),
          onClick --> (_ => pasting.update(!_))),
      ),
      child.maybe <-- pasting.signal.map(on =>
        Option.when(on)(
          div(
            cls := "card", cls := tw"flex flex-col gap-2",
            textArea(controlled(value <-- paste, onInput.mapToValue --> paste), rows := 5, autoCapitalize := "none",
              placeholder := "1 1/2 cups flour, sifted\n2 lbs ground beef"),
            child <-- preview.map(list =>
              if list.isEmpty then emptyNode
              else ul(cls := "list", list.map(i => li(cls := tw"border-0 border-b border-(--line) py-2 flex justify-between gap-3", span(Ingredients.format(i)), span(cls := "hint", if i.onList then "on list" else "off list"))))
            ),
            button(
              typ := "button", cls := "button",
              disabled <-- preview.map(_.isEmpty),
              child.text <-- preview.map(l => s"Add ${if l.isEmpty then "" else l.size.toString} ${if l.size == 1 then "row" else "rows"}"),
              onClick --> { _ =>
                val added = Forms.ingredientLines(paste.now(), newId)
                items.update(_ ++ added)
                paste.set("")
                pasting.set(false)
              },
            ),
          )
        )
      ),
      child.maybe <-- items.signal.map(l => Option.when(l.isEmpty)(p(cls := "muted", "Nothing yet. Add a row or paste a list."))),
      ul(cls := "list", children <-- items.signal.split(_.id)(row)),
      button(typ := "button", cls := "button", cls := tw"w-full", "+ Add ingredient",
        onClick --> (_ => items.update(_ :+ Ingredient(newId(), "")))),
    )

  // ---- What each step uses ----

  /** Ticking stores the ingredient's id, never its text, so renaming one updates every step. */
  private def stepClaims(parsed: List[Step], ingredients: List[Ingredient], kept: Var[List[Step]]): Node =
    val usable = ingredients.filter(_.name.trim.nonEmpty)
    if parsed.isEmpty || usable.isEmpty then emptyNode
    else
      sectionTag(
        cls := tw"flex flex-col gap-1",
        h2("What each step uses"),
        p(cls := "hint", "Optional. The ones you pick show alongside the step while cooking."),
        parsed.zipWithIndex.map { (step, n) =>
          div(
            cls := "card",
            p(cls := tw"m-0", strong(s"${n + 1}. "), step.text),
            div(
              cls := "chips",
              usable.map { i =>
                val on = step.uses.contains(i.id)
                button(
                  typ := "button", cls := "chip", aria.pressed := on.toString,
                  onClick --> (_ => kept.set(parsed.map(s =>
                    if s.id != step.id then s
                    else s.copy(uses = if on then s.uses.filterNot(_ == i.id) else s.uses :+ i.id)
                  ))),
                  Ingredients.format(i),
                )
              },
            ),
          )
        },
      )
