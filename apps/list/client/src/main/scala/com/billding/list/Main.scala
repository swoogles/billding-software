package com.billding.list

import com.billding.platform.client.{Button, Card, Page, Pwa, Section, Text, UserDoc}
import com.raquo.laminar.api.L.{*, given}

/** List's page: each person's list, saved on the device and the server. */
object Main:
  private val notes = UserDoc("list.notes", Notes())
  private val draft = Var("")

  def main(args: Array[String]): Unit =
    Pwa.Offline.register()
    notes.load()
    Page.render(Page("List")(
      notes.notice.view,
      Section("Add something")(
        form(
          cls := "row",
          onSubmit.preventDefault --> (_ => add()),
          input(typ := "text", placeholder := "Something to keep", maxLength := Notes.MaxText, controlled(value <-- draft, onInput.mapToValue --> draft)),
          button(typ := "submit", cls := "button primary", "Add"),
        ),
      ),
      child <-- notes.signal.map {
        case None                         => Text.muted("Loading…")
        case Some(n) if n.items.isEmpty   => Text.muted("Nothing yet.")
        case Some(n) =>
          Card(ul(cls := "list", n.items.zipWithIndex.map((item, i) =>
            li(span(item), Button.quiet("Remove", onClick --> (_ => notes.update(d => d.copy(items = d.items.patch(i, Nil, 1))))))
          )))
      },
    ))

  private def add(): Unit =
    val text = draft.now().trim
    if text.nonEmpty then
      notes.update(n => n.copy(items = n.items :+ text))
      draft.set("")
