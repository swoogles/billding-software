package com.billding.dance

import com.billding.platform.client.{Actions, Button, Field, Http, Notice, Settings, Text}
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

/** Settings → Piece leaders, for admins only: who leads each piece. Pick someone who has signed
  * in, or type an email; either way they lead the piece as soon as they sign in, with Google or an
  * emailed link.
  */
private[dance] object LeaderAdmin:
  private val board  = Var(Option.empty[LeaderBoard])
  private val notice = Notice()
  private val Other  = "__other__"

  /** Anyone else gets a 401 or 403, and sees nothing. */
  private lazy val loaded: Unit =
    Http.get[LeaderBoard]("/api/leaders").foreach(_.foreach(b => board.set(Some(b))))

  private def send(request: Future[Either[String, LeaderBoard]]): Unit =
    request.foreach {
      case Right(b) => board.set(Some(b)); notice.clear()
      case Left(e)  => notice.fail(e)
    }

  private def add(form: LeaderForm): Unit = send(Http.post[LeaderBoard]("/api/leaders", form.toJson))
  private def remove(l: PieceLeader): Unit =
    send(Http.post[LeaderBoard]("/api/leaders/remove", LeaderForm(l.piece, l.email).toJson))

  def view: HtmlElement =
    loaded
    div(child.maybe <-- board.signal.map(_.map(section)))

  private def section(b: LeaderBoard): HtmlElement =
    Settings.section("Piece leaders",
      Text.hint("Leaders post their pieces' videos, to-dos and cues. Admins and people granted the whole app lead every piece."),
      notice.view,
      div(
        Butte.pieces.map { piece =>
          val mine = b.leaders.filter(_.piece == piece.id)
          div(cls := tw"mt-3",
            strong(piece.name),
            if mine.isEmpty then Text.hint("No leaders yet.")
            else ul(cls := "list", mine.map(l => li(
              cls := tw"flex items-center justify-between gap-2 wrap-anywhere",
              span(l.email),
              Button.quiet("✕", cls := tw"min-h-11 min-w-11 no-underline!", aria.label := s"Remove ${l.email} as a leader of ${piece.name}", onClick --> (_ => remove(l))),
            ))),
          )
        },
      ),
      addForm(b),
    )

  private def addForm(b: LeaderBoard): HtmlElement =
    val piece  = Var(Butte.pieces.head.id)
    val person = Var("")
    val typed  = Var("")
    val email  = person.signal.combineWith(typed.signal).map((p, t) => if p == Other then t.trim else p)
    def candidates(id: String) = b.people.filterNot(e => b.leaders.exists(l => l.piece == id && l.email == e))
    form(cls := tw"mt-4",
      onSubmit.preventDefault --> (_ => {
        val e = if person.now() == Other then typed.now().trim else person.now()
        if e.nonEmpty then add(LeaderForm(piece.now(), e))
      }),
      strong("Add a leader"),
      Field("Piece", select(
        Butte.pieces.map(p => option(value := p.id, p.name)),
        onChange.mapToValue --> (v => { piece.set(v); person.set("") }),
      )),
      Field("Who", select(
        controlled(value <-- person.signal, onChange.mapToValue --> person.writer),
        option(value := "", "Choose someone who has signed in…"),
        children <-- piece.signal.map(id => candidates(id).map(e => option(value := e, e))),
        option(value := Other, "Someone else (type their email)"),
      )),
      child.maybe <-- person.signal.map(p => Option.when(p == Other)(
        Field("Their email", input(typ := "email", required := true, placeholder := "dancer@example.com",
          onInput.mapToValue --> typed.writer),
          "Use the address they sign in with. Google or an emailed link both work.")
      )),
      Actions(button(typ := "submit", cls := "button primary", "Add leader", disabled <-- email.map(_.isEmpty))),
    )
