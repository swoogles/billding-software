package com.billding.platform.client

import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js

/** Photos made small on the phone before they're sent: at most `longEdge` pixels on the longest
  * side, as a JPEG, the right way up, with anything see-through on white. Phone photos are big, and
  * the extra pixels only cost upload time.
  */
object Photo:
  /** The browser can't draw it (HEIC on some phones, or not a picture at all). */
  final class CouldNotOpen(val name: String) extends Exception(s"Could not open ${if name.isEmpty then "a photo" else name}. Try a JPEG or PNG.")

  /** Width and height scaled to fit `longEdge`; never made bigger. */
  def fit(width: Double, height: Double, longEdge: Int): (Int, Int) =
    val scale = math.min(1.0, longEdge / math.max(width, height))
    (math.max(1, math.round(width * scale).toInt), math.max(1, math.round(height * scale).toInt))

  /** The JPEG as a file to upload. */
  def blob(file: dom.File, longEdge: Int, quality: Double = 0.85): Future[dom.Blob] =
    drawn(file, longEdge).flatMap { canvas =>
      val done = Promise[dom.Blob]()
      canvas.asInstanceOf[js.Dynamic].toBlob(
        (b: dom.Blob) => (if b == null then done.failure(CouldNotOpen(file.name)) else done.success(b)): Unit, "image/jpeg", quality)
      done.future
    }

  /** The JPEG as a `data:` URL, to show or to put in JSON. */
  def dataUrl(file: dom.File, longEdge: Int, quality: Double = 0.85): Future[String] =
    drawn(file, longEdge).map(_.toDataURL("image/jpeg", quality))

  /** The JPEG in base64, without the `data:` part. */
  def base64(file: dom.File, longEdge: Int, quality: Double = 0.85): Future[String] =
    dataUrl(file, longEdge, quality).map(Files.afterComma)

  private def drawn(file: dom.File, longEdge: Int): Future[dom.HTMLCanvasElement] =
    val done = Promise[dom.HTMLCanvasElement]()
    val img  = dom.document.createElement("img").asInstanceOf[dom.HTMLImageElement]
    val url  = dom.URL.createObjectURL(file)
    img.onload = _ =>
      dom.URL.revokeObjectURL(url)
      val canvas = dom.document.createElement("canvas").asInstanceOf[dom.HTMLCanvasElement]
      val (w, h) = fit(img.naturalWidth, img.naturalHeight, longEdge)
      canvas.width = w
      canvas.height = h
      val ctx = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
      ctx.fillStyle = "#ffffff"
      ctx.fillRect(0, 0, w, h)
      ctx.drawImage(img, 0, 0, w, h)
      done.trySuccess(canvas): Unit
    img.addEventListener("error", (_: dom.Event) => { dom.URL.revokeObjectURL(url); done.tryFailure(CouldNotOpen(file.name)): Unit })
    img.src = url
    done.future
