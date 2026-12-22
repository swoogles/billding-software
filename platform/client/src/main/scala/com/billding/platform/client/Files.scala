package com.billding.platform.client

import org.scalajs.dom

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.typedarray.Uint8Array
import scala.util.Try

/** Files to and from the server, with progress (0 to 1) for the big ones. */
object Files:
  /** What's in the file, in base64, to put in JSON. */
  def base64(file: dom.Blob): Future[String] =
    val read   = Promise[String]()
    val reader = new dom.FileReader()
    reader.onload = _ => read.trySuccess(afterComma(reader.result.toString)): Unit
    reader.onerror = _ => read.tryFailure(new Exception("Couldn’t read that file.")): Unit
    reader.readAsDataURL(file)
    read.future

  /** The base64 part of a `data:` URL. */
  private[client] def afterComma(dataUrl: String): String = dataUrl.substring(dataUrl.indexOf(',') + 1)

  /** The body of a reply, as it comes in. `expected` is its size, for when the server didn't say. */
  def download(reply: dom.Response, contentType: String, expected: Double, progress: Double => Unit): Future[dom.Blob] =
    val total  = Option(reply.headers.get("Content-Length")).flatMap(_.toDoubleOption).getOrElse(expected)
    val reader = reply.body.asInstanceOf[js.Dynamic].getReader()
    val chunks = js.Array[js.Any]()
    var got    = 0.0
    def pump(): Future[dom.Blob] =
      reader.read().asInstanceOf[js.Promise[js.Dynamic]].toFuture.flatMap { step =>
        if step.done.asInstanceOf[Boolean] then
          Future.successful(new dom.Blob(chunks.asInstanceOf[js.Array[dom.BlobPart]], new dom.BlobPropertyBag { `type` = contentType }))
        else
          val chunk = step.value.asInstanceOf[Uint8Array]
          chunks.push(chunk)
          got += chunk.length
          if total > 0 then progress(math.min(1.0, got / total))
          pump()
      }
    pump()

  /** PUTs a file at `url` (an upload link to a bucket, say). A failure is in words. */
  def put(url: String, file: dom.File, progress: Double => Unit): Future[Either[String, Unit]] =
    val done = Promise[Either[String, Unit]]()
    val xhr  = new dom.XMLHttpRequest()
    xhr.open("PUT", url)
    xhr.upload.addEventListener("progress", (e: dom.ProgressEvent) => if e.lengthComputable then progress(e.loaded / e.total))
    xhr.onload = _ => done.trySuccess(if xhr.status / 100 == 2 then Right(()) else Left(s"The upload didn't go through (${xhr.status}). Try again.")): Unit
    xhr.onerror = _ => done.trySuccess(Left("The upload stopped. Check your connection and try again.")): Unit
    xhr.send(file)
    done.future

/** Big files kept on the device (IndexedDB), each under a key at a version, so they open at once
  * and offline and are fetched again only when there's a newer one: Move the Butte's songs and videos.
  * Give each kind of file its own `db`. Renaming a `db` or `store` in use loses what phones have kept.
  */
final class KeptFiles(db: String, store: String):
  private def request[A](r: js.Dynamic): Future[A] =
    val p = Promise[A]()
    r.onsuccess = (_: js.Any) => p.trySuccess(r.result.asInstanceOf[A]): Unit
    r.onerror = (_: js.Any) => p.tryFailure(new Exception(Try(r.error.message.toString).getOrElse("storage error"))): Unit
    p.future

  private lazy val opened: Future[js.Dynamic] =
    val idb = dom.window.asInstanceOf[js.Dynamic].indexedDB
    if js.isUndefined(idb) then Future.failed(new Exception("no storage on this browser"))
    else
      val open = idb.open(db, 1)
      open.onupgradeneeded = (_: js.Any) => open.result.createObjectStore(store): Unit
      request[js.Dynamic](open)

  private def in(mode: String): Future[js.Dynamic] = opened.map(_.transaction(store, mode).objectStore(store))

  private def versionOf(kept: js.Dynamic): Option[String] = kept.version.asInstanceOf[js.UndefOr[String]].toOption

  /** The version kept of each file, by key. Empty where there's no storage. */
  def versions: Future[Map[String, String]] =
    in("readonly").flatMap { s =>
      val p      = Promise[Map[String, String]]()
      val out    = Map.newBuilder[String, String]
      val cursor = s.openCursor()
      cursor.onsuccess = (_: js.Any) =>
        val c = cursor.result
        if c == null then p.trySuccess(out.result()): Unit
        else
          versionOf(c.value).foreach(out += c.key.asInstanceOf[String] -> _)
          c.continue(): Unit
      cursor.onerror = (_: js.Any) => p.tryFailure(new Exception("storage error")): Unit
      p.future
    }.recover(_ => Map.empty)

  /** The file and its version; None if it isn't here, or was kept without a version. */
  def load(key: String): Future[Option[(String, dom.Blob)]] =
    in("readonly").flatMap(s => request[js.Any](s.get(key))).map { r =>
      Option(r).filterNot(js.isUndefined).map(_.asInstanceOf[js.Dynamic])
        .flatMap(kept => versionOf(kept).map(_ -> kept.blob.asInstanceOf[dom.Blob]))
    }

  /** Keeps the file (in place of an older version) and asks the browser not to clear it. */
  def save(key: String, version: String, file: dom.Blob): Future[Unit] =
    KeptFiles.persist()
    in("readwrite").flatMap(s => request[js.Any](s.put(js.Dynamic.literal(version = version, blob = file), key))).map(_ => ())

  /** Drops every file that isn't in `current` (key to version) any more. */
  def tidy(current: Map[String, String]): Unit =
    versions.foreach(_.foreach { (key, version) =>
      if !current.get(key).contains(version) then in("readwrite").foreach(_.delete(key))
    })

object KeptFiles:
  /** Ask the browser not to clear this site's storage when space runs low. */
  def persist(): Unit =
    val storage = dom.window.navigator.asInstanceOf[js.Dynamic].storage
    if !js.isUndefined(storage) && !js.isUndefined(storage.persist) then Try(storage.persist()): Unit
