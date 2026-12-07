package com.billding.sayings

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** Our daughter's sayings: write one down, and read them all back. */
object Main:

  final case class Saying(id: String, text: String, authorName: String, createdAt: String, photos: List[String], mine: Boolean)

  private val NameKey = "sayings.authorName"

  // The full list loads only when someone asks for it (the #all view).
  private val sayings  = Var(List.empty[Saying])
  private val loading  = Var(false)
  private var loaded   = false
  private val count    = Var(Option.empty[Int])
  private val birthDate = Var(Option.empty[js.Date])
  // From the server (SAYINGS_CHILD_NAME), so her name isn't in this public code.
  private val title    = Var("Sayings")
  private val random   = Var(Option.empty[Saying])
  // The saying just written, shown on the home view in place of the random one.
  private val justSaved = Var(Option.empty[Saying])
  private val showAll  = Var(dom.window.location.hash == "#all")
  private val error    = Var(Option.empty[String])
  private val draft    = Var("")
  private val files    = Var(List.empty[dom.File])
  private val saving   = Var(false)
  private val search   = Var("")
  private val name     = Var(Option(dom.window.localStorage.getItem(NameKey)).getOrElse(""))
  // Bumped to clear the file input after a save (its value can't be bound).
  private val fileInputKey = Var(0)

  def main(args: Array[String]): Unit =
    loadAbout()
    loadRandom()
    if showAll.now() then loadAll()
    dom.window.addEventListener("hashchange", (_: dom.Event) => {
      showAll.set(dom.window.location.hash == "#all")
      if showAll.now() then loadAll()
    })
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

  private def getJson(url: String): Future[js.Dynamic] =
    dom.fetch(url).toFuture.flatMap(r => if r.ok then r.json().toFuture else failure(r)).map(_.asInstanceOf[js.Dynamic])

  private def loadAbout(): Unit =
    getJson("/api/about").onComplete(_.foreach { d =>
      count.set(Some(d.count.asInstanceOf[Int]))
      d.title.asInstanceOf[js.UndefOr[String]].foreach { t => title.set(t); dom.document.title = t }
      d.birthDate.asInstanceOf[js.UndefOr[String]].toOption.foreach(b => birthDate.set(Some(new js.Date(s"${b}T00:00:00"))))
    })

  private def loadRandom(): Unit =
    val not = random.now().fold("")(s => s"?not=${s.id}")
    getJson(s"/api/entries/random$not").onComplete(_.fold(
      e => error.set(Some(s"Couldn't load a saying: ${e.getMessage}")),
      d => random.set(Option(d).filterNot(js.isUndefined).filter(_ != null).map(parse)),
    ))

  private def loadAll(): Unit =
    if !loaded then
      loading.set(true)
      getJson("/api/entries")
        .map(_.asInstanceOf[js.Array[js.Dynamic]].toList.map(parse))
        .onComplete { result =>
          loading.set(false)
          result.fold(e => error.set(Some(s"Couldn't load the sayings: ${e.getMessage}")), all => { loaded = true; sayings.set(all) })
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
              val saying = parse(created.asInstanceOf[js.Dynamic])
              if loaded then sayings.update(saying :: _)
              justSaved.set(Some(saying))
              count.update(_.map(_ + 1))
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
          updated => {
            val u = parse(updated.asInstanceOf[js.Dynamic])
            def swap(o: Option[Saying]) = o.map(s => if s.id == u.id then u else s)
            sayings.update(_.map(s => if s.id == u.id then u else s)); random.update(swap); justSaved.update(swap)
          },
        ))

  private def delete(saying: Saying): Unit =
    if dom.window.confirm("Delete this saying? This can't be undone.") then
      val init = new dom.RequestInit {}
      init.method = dom.HttpMethod.DELETE
      dom.fetch(s"/api/entries/${saying.id}", init).toFuture
        .flatMap(r => if r.ok then Future.unit else failure(r))
        .onComplete(_.fold(e => error.set(Some(s"Not deleted: ${e.getMessage}")), _ => {
          sayings.update(_.filterNot(_.id == saying.id))
          count.update(_.map(_ - 1))
          if random.now().exists(_.id == saying.id) then loadRandom()
          if justSaved.now().exists(_.id == saying.id) then justSaved.set(None)
        }))

  private def rename(): Unit =
    Option(dom.window.prompt("Your name, shown on what you write:", name.now())).map(_.trim).filter(_.nonEmpty).foreach { n =>
      dom.window.localStorage.setItem(NameKey, n)
      name.set(n)
    }

  // ---- The page ----

  private def when(iso: String): String =
    new js.Date(iso).asInstanceOf[js.Dynamic]
      .toLocaleString(js.undefined, js.Dynamic.literal(dateStyle = "medium", timeStyle = "short")).asInstanceOf[String]

  /** How old she was on that date: "2 years, 4 months old", or "5 months old" before her first. */
  private def ageOn(iso: String, born: js.Date): String =
    val d      = new js.Date(iso)
    var months = (d.getFullYear() - born.getFullYear()) * 12 + (d.getMonth() - born.getMonth())
    if d.getDate() < born.getDate() then months -= 1
    val (y, m) = (months.toInt / 12, months.toInt % 12)
    def plural(n: Int, unit: String) = s"$n $unit${if n == 1 then "" else "s"}"
    if months < 0 then "before she was born"
    else if y == 0 then s"${plural(m, "month")} old"
    else if m == 0 then s"${plural(y, "year")} old"
    else s"${plural(y, "year")}, ${plural(m, "month")} old"

  private def app: HtmlElement =
    div(
      cls := "page",
      h1(a(href := "#", child.text <-- title.signal)),
      child.maybe <-- error.signal.map(_.map(e => p(cls := "error", e, onClick --> (_ => error.set(None))))),
      child <-- showAll.signal.map(if _ then allView else homeView),
    )

  private def homeView: HtmlElement =
    div(
      compose,
      child.maybe <-- justSaved.signal.map(_.map(s => div(h2("Saved"), card(s)))),
      div(
        cls := "section-head",
        h2("From the archive"),
        button(cls := "small", "Another", onClick --> (_ => loadRandom())),
      ),
      child <-- random.signal.map(_.fold[HtmlElement](p(cls := "muted", "Nothing written down yet."))(card)),
      a(
        cls := "see-all", href := "#all",
        child.text <-- count.signal.map(_.fold("See all the sayings")(n => s"See all $n sayings")),
      ),
    )

  private def allView: HtmlElement =
    div(
      a(href := "#", cls := "back", "← Write one down"),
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
      div(
        cls := "when",
        span(cls := "date", when(s.createdAt)),
        child.maybe <-- birthDate.signal.map(_.map(b => span(cls := "age", ageOn(s.createdAt, b)))),
      ),
      Option.when(s.text.nonEmpty)(p(cls := "text", s.text)),
      Option.when(s.photos.nonEmpty)(
        div(cls := "photos", s.photos.map(id => a(href := s"/photos/$id", target := "_blank", img(src := s"/photos/$id", loadingAttr := "lazy", alt := "photo"))))
      ),
      div(
        cls := "meta",
        span(s"written by ${s.authorName}"),
        label(cls := "link", "add photo",
          input(typ := "file", accept := "image/*", multiple := true, display := "none",
            onChange.mapToFiles --> (fs => addPhotos(s, fs.toList)))),
        Option.when(s.mine)(a(href := "#", cls := "link", "delete", onClick.preventDefault --> (_ => delete(s)))),
      ),
    )

  private val loadingAttr = htmlAttr("loading", com.raquo.laminar.codecs.StringAsIsCodec)
