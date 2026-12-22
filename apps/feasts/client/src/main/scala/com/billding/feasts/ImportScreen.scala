package com.billding.feasts

import com.billding.platform.text.*
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** Starting a new recipe: a link, photos of the pages, or a reply pasted from the Claude app. Each
  * ends in the same place: RecipeImport.parse, then the form to check it over.
  */
object ImportScreen:
  val MaxPhotos = 6
  // Claude scales anything bigger down to about this anyway, so more pixels only cost upload time.
  private val LongEdge = 1568
  private val Quality  = 0.85
  private val MaxUploadChars = 9_000_000

  final class ImportFailed(message: String) extends Exception(message)

  private final case class Picked(file: dom.File, url: String)

  /** `onImport` returns false to stay put (the person kept what they'd typed). */
  def apply(initialLink: Option[String], review: Boolean, onImport: (RecipeDraft, List[String]) => Boolean, onManual: () => Unit): HtmlElement =
    val link    = Var(initialLink.getOrElse(""))
    val picked  = Var(List.empty[Picked])
    val reading = Var(Option.empty[String]) // "link" or "photos"
    val pasted  = Var("")
    val copied  = Var(Option.empty[Boolean])
    val error   = Var(Option.empty[String])
    val busy    = reading.signal.map(_.isDefined)
    var fileInput: dom.html.Input = null

    def fill(reply: String, onFailure: String, sourceUrl: Option[String] = None): Boolean =
      RecipeImport.parse(reply, RecipeForm.newId) match
        case Left(problem) =>
          error.set(Some(s"$problem $onFailure"))
          false
        case Right(RecipeImport.Imported(draft, warnings)) =>
          // The link the recipe came from beats anything Claude found on the page.
          val d = sourceUrl.fold(draft)(u => draft.copy(sourceUrl = Some(u)))
          val ok = onImport(d, warnings)
          if ok then error.set(None)
          ok

    def run(kind: String)(work: => Future[Unit]): Unit =
      reading.set(Some(kind))
      error.set(None)
      work.recover {
        case e: ImportFailed => error.set(Some(e.getMessage))
        case _               => error.set(Some("Something went wrong. Try again."))
      }.onComplete(_ => reading.set(None))

    def readLink(value: String): Unit =
      Links.first(value) match
        case None => error.set(Some("Paste the whole web address, starting with https://"))
        case Some(target) =>
          link.set(target)
          run("link") {
            send(Map("url" -> target).toJson).map { reply =>
              if fill(reply, "Try again, or use Import from photos.", Some(target)) then link.set("")
            }
          }

    def readPhotos(): Unit =
      run("photos") {
        Future.sequence(picked.now().map(p => if isPdf(p.file) then asPdf(p.file) else shrink(p.file))).flatMap { photos =>
          val body = s"""{"photos":[${photos.map((t, d) => s"""{"mediaType":${t.toJson},"data":${d.toJson}}""").mkString(",")}]}"""
          if body.length > MaxUploadChars then
            Future.failed(ImportFailed(
              if picked.now().exists(p => isPdf(p.file)) then "That PDF is too large to send (about 6 MB at most). Try screenshots of the recipe pages instead."
              else "Those photos are too large to send together. Try fewer at a time."
            ))
          else send(body)
        }.map { reply =>
          if fill(reply, "Try again, or use the Claude app below.") then clearPhotos()
        }
      }

    def clearPhotos(): Unit =
      picked.now().foreach(p => dom.URL.revokeObjectURL(p.url))
      picked.set(Nil)

    def addPhotos(files: dom.FileList): Unit =
      val chosen = (0 until files.length).map(files(_)).filter(f => f.`type`.startsWith("image/") || isPdf(f) || f.`type`.isEmpty).toList
      fileInput.value = "" // so the same photo can be picked again
      if chosen.nonEmpty then
        val room = MaxPhotos - picked.now().size
        error.set(Option.when(chosen.size > room)(s"Up to $MaxPhotos photos per recipe."))
        picked.update(_ ++ chosen.take(room).map(f => Picked(f, dom.URL.createObjectURL(f))))

    sectionTag(
      cls := "recipe-import",
      // Agent links never start extraction on mount, reload or preview.
      onMountCallback(_ => if !review then initialLink.foreach(readLink)),
      if review then p(cls := "hint", "Importing uses paid AI extraction. Review the link before confirming. You can edit the recipe before saving.") else emptyNode,
      onUnmountCallback(_ => picked.now().foreach(p => dom.URL.revokeObjectURL(p.url))),
      label(cls := "import-label", forId := "recipe-link", "Paste a link to the recipe"),
      div(
        cls := "link-row",
        input(
          idAttr := "recipe-link", typ := "url", inputMode := "url", placeholder := "https://…",
          autoCapitalize := "none", spellCheck := false, htmlAttr("autocorrect", com.raquo.laminar.codecs.StringAsIsCodec) := "off",
          disabled <-- busy,
          controlled(value <-- link, onInput.mapToValue --> { v => link.set(v); error.set(None) }),
          onKeyDown.filter(_.key == "Enter").preventDefault --> (_ => if !review && link.now().trim.nonEmpty && reading.now().isEmpty then readLink(link.now())),
        ),
        button(
          typ := "button", cls := "button primary",
          disabled <-- link.signal.combineWith(busy).map((l, b) => l.trim.isEmpty || b),
          child.text <-- reading.signal.map(r => if r.contains("link") then "Reading…" else if review then "Confirm paid import" else "Import"),
          onClick --> (_ => readLink(link.now())),
        ),
      ),
      p(cls := "import-or", "or"),
      child <-- picked.signal.map { list =>
        if list.isEmpty then emptyNode
        else
          ol(cls := "photo-strip", list.zipWithIndex.map { (photo, n) =>
            li(
              if isPdf(photo.file) then div(cls := "pdf-tile", span("PDF"), span(cls := "pdf-name", photo.file.name))
              else img(src := photo.url, alt := s"Page ${n + 1}"),
              button(typ := "button", cls := "photo-remove", aria.label := s"Remove page ${n + 1}", "✕", disabled <-- busy,
                onClick --> { _ => dom.URL.revokeObjectURL(photo.url); picked.update(_.filterNot(_ eq photo)) }),
            )
          })
      },
      input(
        typ := "file", accept := "image/*,application/pdf", multiple := true, hidden := true,
        onMountCallback(ctx => fileInput = ctx.thisNode.ref),
        onChange --> (e => addPhotos(e.target.asInstanceOf[dom.html.Input].files)),
      ),
      child <-- picked.signal.map(_.size).distinct.map { n =>
        if n == 0 then
          button(typ := "button", cls := "button photo-pick", disabled <-- busy, onClick --> (_ => fileInput.click()),
            "Take or choose photos, or a PDF", span(cls := "hint", "A photo for each page of the recipe"))
        else
          div(
            cls := "photo-actions",
            if n < MaxPhotos then button(typ := "button", cls := "button", "Add a page", disabled <-- busy, onClick --> (_ => fileInput.click())) else emptyNode,
            button(typ := "button", cls := "button primary", disabled <-- busy, onClick --> (_ => readPhotos()),
              child.text <-- reading.signal.combineWith(picked.signal).map { (r, list) =>
                val what = if list.forall(p => isPdf(p.file)) then (if n == 1 then "PDF" else s"$n PDFs") else if n == 1 then "photo" else s"$n pages"
                if r.contains("photos") then "Reading…" else s"Import $what"
              }),
          )
      },
      child.maybe <-- busy.map(b => Option.when(b)(p(cls := "hint import-wait", "Reading the recipe. This can take up to a minute."))),
      child.maybe <-- error.signal.map(_.map(e => p(cls := "error", role := "alert", e))),
      div(
        cls := "import-fallbacks",
        button(typ := "button", cls := "text-button", "Type it in yourself", disabled <-- busy, onClick --> (_ => onManual())),
        detailsTag(
          cls := "import-manual",
          summaryTag("Use the Claude app instead"),
          ol(cls := "import-steps",
            li("Copy the prompt."),
            li("In Claude, paste it and attach every page of the recipe in one message."),
            li("Copy Claude's reply and paste it below."),
          ),
          button(typ := "button", cls := "button", child.text <-- copied.signal.map(c => if c.contains(true) then "Copied" else "Copy prompt"),
            onClick --> { _ =>
              dom.window.navigator.clipboard.writeText(RecipeImport.PhotoPrompt).toFuture
                .onComplete(r => copied.set(Some(r.isSuccess)))
            }),
          child.maybe <-- copied.signal.map(c => Option.when(c.contains(false))(div(
            p(cls := "hint", "Could not reach the clipboard. Select and copy this instead:"),
            textArea(readOnly := true, rows := 5, aria.label := "Prompt for Claude", defaultValue := RecipeImport.PhotoPrompt),
          ))),
          textArea(
            rows := 5, autoCapitalize := "none", spellCheck := false, placeholder := "Paste Claude's reply", aria.label := "Claude's reply",
            controlled(value <-- pasted, onInput.mapToValue --> { v => pasted.set(v); error.set(None) }),
          ),
          button(typ := "button", cls := "button primary", "Fill in the recipe",
            disabled <-- pasted.signal.combineWith(busy).map((t, b) => t.trim.isEmpty || b),
            onClick --> (_ => if fill(pasted.now(), "Copy its whole reply and try again.") then pasted.set(""))),
        ),
      ),
    )

  /** Sends a link or photos; Claude's reply comes back as text. */
  private def send(body: String): Future[String] =
    if !dom.window.navigator.onLine then Future.failed(ImportFailed("Importing a recipe needs a connection."))
    else
      val init = new dom.RequestInit {}
      init.method = dom.HttpMethod.POST
      init.headers = js.Dictionary("Content-Type" -> "application/json")
      init.body = body
      // The server gives up on Claude at 75 seconds; this only guards a stuck connection.
      init.signal = js.Dynamic.global.AbortSignal.timeout(90000).asInstanceOf[dom.AbortSignal]
      dom.fetch("/api/import", init).toFuture
        .recoverWith(_ => Future.failed(ImportFailed("Could not reach the server. Check your connection and try again.")))
        .flatMap { r =>
          r.text().toFuture.map { text =>
            val fields = text.fromJson[Map[String, String]].toOption.getOrElse(Map.empty)
            fields.get("text").filter(_ => r.ok).getOrElse(
              throw ImportFailed(fields.getOrElse("error", s"The server could not read the recipe (error ${r.status})."))
            )
          }
        }

  private def isPdf(f: dom.File) = f.`type` == "application/pdf" || f.name.toLowerCase.endsWith(".pdf")

  /** A PDF goes as it is: Claude reads its pages, text and pictures alike. */
  private def asPdf(file: dom.File): Future[(String, String)] =
    file.asInstanceOf[js.Dynamic].arrayBuffer().asInstanceOf[js.Promise[js.typedarray.ArrayBuffer]].toFuture.map { buffer =>
      val bytes = new js.typedarray.Uint8Array(buffer)
      // In chunks: one huge String.fromCharCode call overflows the stack.
      val sb = new StringBuilder
      var i  = 0
      while i < bytes.length do
        val end = math.min(i + 0x8000, bytes.length)
        sb.append(js.Dynamic.global.String.fromCharCode.applyDynamic("apply")(null, bytes.subarray(i, end)).asInstanceOf[String])
        i = end
      ("application/pdf", dom.window.btoa(sb.toString))
    }

  /** Scaled down and re-encoded as JPEG, turned the right way up, transparency filled with white. */
  private def shrink(file: dom.File): Future[(String, String)] =
    val opts = js.Dynamic.literal(imageOrientation = "from-image")
    js.Dynamic.global.createImageBitmap(file, opts).asInstanceOf[js.Promise[js.Dynamic]].toFuture
      .recoverWith(_ => Future.failed(ImportFailed(s"Could not open ${Option(file.name).filter(_.nonEmpty).getOrElse("a photo")}. Try a JPEG or PNG.")))
      .map { bitmap =>
        val w     = bitmap.width.asInstanceOf[Double]
        val h     = bitmap.height.asInstanceOf[Double]
        val scale = math.min(1.0, LongEdge / math.max(w, h))
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = math.round(w * scale).toInt
        canvas.height = math.round(h * scale).toInt
        val ctx = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        ctx.fillStyle = "#ffffff"
        ctx.fillRect(0, 0, canvas.width, canvas.height)
        ctx.drawImage(bitmap.asInstanceOf[dom.html.Image], 0, 0, canvas.width, canvas.height)
        bitmap.close()
        val dataUrl = canvas.toDataURL("image/jpeg", Quality)
        ("image/jpeg", dataUrl.substring(dataUrl.indexOf(',') + 1))
      }
