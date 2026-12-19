package com.billding.dance

import com.billding.platform.client.Http
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.scalajs.js.typedarray.Uint8Array
import scala.util.Try

/** The videos on this phone: each downloaded once from the bucket and kept in the app's own
  * storage (IndexedDB), so it plays instantly and offline, for months, without downloading again.
  * A video a leader removed or remade is cleared to free the space.
  */
private[dance] object VideoFiles:
  private val Db    = "dance-videos"
  private val Store = "videos"

  private def request[A](r: js.Dynamic): Future[A] =
    val p = Promise[A]()
    r.onsuccess = (_: js.Any) => p.trySuccess(r.result.asInstanceOf[A]): Unit
    r.onerror = (_: js.Any) => p.tryFailure(new Exception(Try(r.error.message.toString).getOrElse("storage error"))): Unit
    p.future

  private lazy val db: Future[js.Dynamic] =
    val idb = dom.window.asInstanceOf[js.Dynamic].indexedDB
    if js.isUndefined(idb) then Future.failed(new Exception("this browser can't keep videos"))
    else
      val open = idb.open(Db, 1)
      open.onupgradeneeded = (_: js.Any) => open.result.createObjectStore(Store): Unit
      request[js.Dynamic](open)

  private def store(mode: String): Future[js.Dynamic] = db.map(_.transaction(Store, mode).objectStore(Store))

  /** Which videos (by id, at which version) this phone has, for the list to show. */
  def saved: Future[Map[String, String]] =
    store("readonly").flatMap { s =>
      val p = Promise[Map[String, String]]()
      val out = Map.newBuilder[String, String]
      val cursor = s.openCursor()
      cursor.onsuccess = (_: js.Any) =>
        val c = cursor.result
        if c == null then p.trySuccess(out.result()): Unit
        else
          out += c.key.asInstanceOf[String] -> c.value.version.asInstanceOf[String]
          c.continue(): Unit
      cursor.onerror = (_: js.Any) => p.tryFailure(new Exception("storage error")): Unit
      p.future
    }.recover(_ => Map.empty)

  def load(v: Video): Future[Option[dom.Blob]] =
    store("readonly").flatMap(s => request[js.Any](s.get(v.id))).map { r =>
      Option(r).filterNot(js.isUndefined).map(_.asInstanceOf[js.Dynamic])
        .filter(_.version.asInstanceOf[String] == v.version).map(_.blob.asInstanceOf[dom.Blob])
    }.recover(_ => None)

  /** Drop what isn't in `keep` (id → version) any more. */
  def tidy(keep: Map[String, String]): Unit =
    saved.foreach(_.foreach { (id, version) =>
      if !keep.get(id).contains(version) then store("readwrite").foreach(_.delete(id))
    })

  /** The phone's copy, or download it (reporting 0–1 as it comes) and keep it. */
  def get(v: Video, progress: Double => Unit): Future[dom.Blob] =
    load(v).flatMap {
      case Some(blob) => Future.successful(blob)
      case None =>
        download(v, progress).map { blob =>
          persist()
          store("readwrite").flatMap(s => request[js.Any](s.put(js.Dynamic.literal(version = v.version, blob = blob), v.id)))
            .failed.foreach(e => dom.console.warn(s"dance: couldn't keep video ${v.id}: ${e.getMessage}"))
          blob
        }
    }

  private def download(v: Video, progress: Double => Unit): Future[dom.Blob] =
    dom.fetch(s"/api/videos/${v.id}/file").toFuture.flatMap { r =>
      if r.status == 401 then Future.failed(new Exception("Sign in to watch the videos."))
      else if !r.ok then Future.failed(new Exception(s"Couldn't get the video (${r.status}). Try again in a moment."))
      else
        val total = Option(r.headers.get("Content-Length")).flatMap(_.toDoubleOption).getOrElse(v.size.toDouble)
        val reader = r.body.asInstanceOf[js.Dynamic].getReader()
        val chunks = js.Array[js.Any]()
        var got = 0.0
        def pump(): Future[dom.Blob] =
          reader.read().asInstanceOf[js.Promise[js.Dynamic]].toFuture.flatMap { step =>
            if step.done.asInstanceOf[Boolean] then
              Future.successful(new dom.Blob(chunks.asInstanceOf[js.Array[dom.BlobPart]], new dom.BlobPropertyBag { `type` = "video/mp4" }))
            else
              val chunk = step.value.asInstanceOf[Uint8Array]
              chunks.push(chunk)
              got += chunk.length
              if total > 0 then progress(math.min(1.0, got / total))
              pump()
          }
        pump()
    }

  /** Ask the browser not to clear the videos when space runs low. */
  def persist(): Unit =
    val storage = dom.window.navigator.asInstanceOf[js.Dynamic].storage
    if !js.isUndefined(storage) && !js.isUndefined(storage.persist) then Try(storage.persist()): Unit

/** A leader's upload: the recording goes straight to the bucket (it's too big for the app's own
  * server), then the server makes the video from it.
  */
private[dance] object VideoUploads:
  def send(file: dom.File, piece: String, title: String, progress: Double => Unit): Future[Either[String, Video]] =
    Http.post[UploadTicket]("/api/videos/uploads", UploadRequest(piece, file.size.toLong).toJson).flatMap {
      case Left(e) => Future.successful(Left(e))
      case Right(ticket) =>
        put(ticket.url, file, progress).flatMap {
          case Left(e)  => Future.successful(Left(e))
          case Right(_) => Http.post[Video]("/api/videos", VideoUpload(ticket.id, piece, title).toJson)
        }
    }

  private def put(url: String, file: dom.File, progress: Double => Unit): Future[Either[String, Unit]] =
    val done = Promise[Either[String, Unit]]()
    val xhr = new dom.XMLHttpRequest()
    xhr.open("PUT", url)
    xhr.upload.addEventListener("progress", (e: dom.ProgressEvent) => if e.lengthComputable then progress(e.loaded / e.total))
    xhr.onload = _ => done.trySuccess(if xhr.status / 100 == 2 then Right(()) else Left(s"The upload didn't go through (${xhr.status}). Try again.")): Unit
    xhr.onerror = _ => done.trySuccess(Left("The upload stopped. Check your connection and try again.")): Unit
    xhr.send(file)
    done.future
