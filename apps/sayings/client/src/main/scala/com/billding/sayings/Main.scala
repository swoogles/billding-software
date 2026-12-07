package com.billding.sayings

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** Morgan's sayings: write one down, and read them all back. */
object Main:

  final case class Saying(id: String, text: String, authorName: String, createdAt: String, photos: List[String], mine: Boolean)

  private val NameKey = "sayings.authorName"

  private val sayings  = Var(List.empty[Saying])
  private val loading  = Var(true)
  private val error    = Var(Option.empty[String])
  private val draft    = Var("")
  private val files    = Var(List.empty[dom.File])
  private val saving   = Var(false)
  private val search   = Var("")
  private val name     = Var(Option(dom.window.localStorage.getItem(NameKey)).getOrElse(""))
  // Bumped to clear the file input after a save (its value can't be bound).
  private val fileInputKey = Var(0)

  def main(args: Array[String]): Unit =
    load()
    render(dom.document.getElementById("app"), app)

  // ---- Talking to the server ----

  private def parse(d: js.Dynamic): Saying =
    Saying(
      d.id.asInstanceOf[String], d.text.asInstanceOf[String], d.authorName.asInstanceOf[String], d.createdAt.asInstanceOf[String],
      d.photos.asInstanceOf[js.Array[String]].toList, d.mine.asInstanceOf[Boolean],
    )

  private def failure(response: dom.Response): Future[Nothing] =
    response.json().toFuture.recover(_ => js.Dynamic.literal()).flatMap { body =>
      val message = body.asInstanceOf[js.Dynamic].error.asInstanceOf[js.UndefOr[String]].getOrElse(s"error ${response.status}")
      Future.failed(Exception(message))
    }

  private def load(): Unit =
    dom.fetch("/api/entries").toFuture
      .flatMap(r => if r.ok then r.json().toFuture else failure(r))
      .map(_.asInstanceOf[js.Array[js.Dynamic]].toList.map(parse))
      .onComplete { result =>
        loading.set(false)
        result.fold(e => error.set(Some(s"Couldn't load the sayings: ${e.getMessage}")), sayings.set)
      }

  /** Phone photos are big: shrink each to at most 2000 pixels on its longest side, as a JPEG. */
  private def shrink(file: dom.File): Future[dom.Blob] =
    val done = Promise[dom.Blob]()
    val img  = dom.document.createElement("img").asInstanceOf[dom.HTMLImageElement]
    val url  = dom.URL.createObjectURL(file)
    img.onload = _ =>
      dom.URL.revokeObjectURL(url)
      val scale  = math.min(1.0, 2000.0 / math.max(img.naturalWidth, img.naturalHeight))
      val canvas = dom.document.createElement("canvas").asInstanceOf[dom.HTMLCanvasElement]
      canvas.width = (img.naturalWidth * scale).round.toInt
      canvas.height = (img.naturalHeight * scale).round.toInt
      canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D].drawImage(img, 0, 0, canvas.width, canvas.height)
      canvas.asInstanceOf[js.Dynamic].toBlob((blob: dom.Blob) => done.success(Option(blob).getOrElse(file)), "image/jpeg", 0.85)
    // A format the browser can't draw (e.g. HEIC on some phones): send it as it is.
    img.addEventListener("error", (_: dom.Event) => { dom.URL.revokeObjectURL(url); done.trySuccess(file); () })
    img.src = url
    done.future

  private def withPhotos(form: dom.FormData, chosen: List[dom.File]): Future[dom.FormData] =
    Future.traverse(chosen)(shrink).map { blobs =>
      blobs.zipWithIndex.foreach((b, i) => form.append("photo", b, s"photo-$i.jpg"))
      form
    }

  private def save(): Unit =
    val text = draft.now().trim
    if text.nonEmpty || files.now().nonEmpty then
      saving.set(true)
      error.set(None)
      val form = dom.FormData()
      form.append("text", text)
      form.append("authorName", name.now().trim)
      withPhotos(form, files.now())
        .flatMap { f =>
          val init = new dom.RequestInit {}
          init.method = dom.HttpMethod.POST
          init.body = f
          dom.fetch("/api/entries", init).toFuture
        }
        .flatMap(r => if r.ok then r.json().toFuture else failure(r))
        .onComplete { result =>
          saving.set(false)
          result.fold(
            e => error.set(Some(s"Not saved: ${e.getMessage}")),
            created => {
              sayings.update(parse(created.asInstanceOf[js.Dynamic]) :: _)
              draft.set("")
              files.set(Nil)
              fileInputKey.update(_ + 1)
            },
          )
        }

  private def addPhotos(saying: Saying, chosen: List[dom.File]): Unit =
    if chosen.nonEmpty then
      withPhotos(dom.FormData(), chosen)
        .flatMap { f =>
          val init = new dom.RequestInit {}
          init.method = dom.HttpMethod.POST
          init.body = f
          dom.fetch(s"/api/entries/${saying.id}/photos", init).toFuture
        }
        .flatMap(r => if r.ok then r.json().toFuture else failure(r))
        .onComplete(_.fold(
          e => error.set(Some(s"Photo not added: ${e.getMessage}")),
          updated => { val u = parse(updated.asInstanceOf[js.Dynamic]); sayings.update(_.map(s => if s.id == u.id then u else s)) },
        ))

  private def delete(saying: Saying): Unit =
    if dom.window.confirm("Delete this saying? This can't be undone.") then
      val init = new dom.RequestInit {}
      init.method = dom.HttpMethod.DELETE
      dom.fetch(s"/api/entries/${saying.id}", init).toFuture
        .flatMap(r => if r.ok then Future.unit else failure(r))
        .onComplete(_.fold(e => error.set(Some(s"Not deleted: ${e.getMessage}")), _ => sayings.update(_.filterNot(_.id == saying.id))))

  private def rename(): Unit =
    Option(dom.window.prompt("Your name, shown on what you write:", name.now())).map(_.trim).filter(_.nonEmpty).foreach { n =>
      dom.window.localStorage.setItem(NameKey, n)
      name.set(n)
    }

  // ---- The page ----

  private def when(iso: String): String =
    new js.Date(iso).asInstanceOf[js.Dynamic]
      .toLocaleString(js.undefined, js.Dynamic.literal(dateStyle = "medium", timeStyle = "short")).asInstanceOf[String]

  private def app: HtmlElement =
    div(
      cls := "page",
      h1("Morgan's sayings"),
      compose,
      child.maybe <-- error.signal.map(_.map(e => p(cls := "error", e, onClick --> (_ => error.set(None))))),
      div(
        cls := "toolbar",
        input(
          typ := "search", cls := "search", placeholder := "Search",
          controlled(value <-- search.signal, onInput.mapToValue --> search),
        ),
        span(cls := "count", text <-- filtered.map(f => s"${f.size} of ${sayings.now().size}")),
      ),
      child <-- loading.signal.map(l => if l then p(cls := "muted", "Loading…") else emptyNode),
      div(children <-- filtered.map(_.map(card))),
    )

  private val filtered: Signal[List[Saying]] =
    sayings.signal.combineWith(search.signal).map { (all, q) =>
      val needle = q.trim.toLowerCase
      if needle.isEmpty then all else all.filter(s => s.text.toLowerCase.contains(needle) || s.authorName.toLowerCase.contains(needle))
    }

  private def compose: HtmlElement =
    div(
      cls := "compose",
      textArea(
        placeholder := "What did she say?",
        rows := 4,
        controlled(value <-- draft.signal, onInput.mapToValue --> draft),
        // Cmd/Ctrl+Enter saves, for typing on a laptop.
        onKeyDown.filter(e => e.key == "Enter" && (e.metaKey || e.ctrlKey)) --> (_ => save()),
      ),
      div(
        cls := "row",
        child <-- fileInputKey.signal.map(_ =>
          label(
            cls := "photo-button",
            "📷 Photos",
            input(typ := "file", accept := "image/*", multiple := true, display := "none",
              onChange.mapToFiles --> (fs => files.set(fs.toList))),
          )
        ),
        child.text <-- files.signal.map(fs => if fs.isEmpty then "" else s"${fs.size} photo${if fs.size == 1 then "" else "s"}"),
        button(
          cls := "save",
          disabled <-- saving.signal.combineWith(draft.signal, files.signal).map((s, d, f) => s || (d.trim.isEmpty && f.isEmpty)),
          child.text <-- saving.signal.map(if _ then "Saving…" else "Save"),
          onClick --> (_ => save()),
        ),
      ),
      p(
        cls := "muted",
        child.text <-- name.signal.map(n => if n.isEmpty then "Writing under your account's name. " else s"Writing as $n. "),
        a(href := "#", "Change", onClick.preventDefault --> (_ => rename())),
      ),
    )

  private def card(s: Saying): HtmlElement =
    div(
      cls := "card",
      Option.when(s.text.nonEmpty)(p(cls := "text", s.text)),
      Option.when(s.photos.nonEmpty)(
        div(cls := "photos", s.photos.map(id => a(href := s"/photos/$id", target := "_blank", img(src := s"/photos/$id", loadingAttr := "lazy", alt := "photo"))))
      ),
      div(
        cls := "meta",
        span(s"${s.authorName} · ${when(s.createdAt)}"),
        label(cls := "link", "add photo",
          input(typ := "file", accept := "image/*", multiple := true, display := "none",
            onChange.mapToFiles --> (fs => addPhotos(s, fs.toList)))),
        Option.when(s.mine)(a(href := "#", cls := "link", "delete", onClick.preventDefault --> (_ => delete(s)))),
      ),
    )

  private val loadingAttr = htmlAttr("loading", com.raquo.laminar.codecs.StringAsIsCodec)
