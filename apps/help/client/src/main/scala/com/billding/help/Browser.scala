package com.billding.help

import com.billding.platform.client.{Http, Pwa}
import org.scalajs.dom
import scala.concurrent.{Future, Promise}
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import zio.json.*

object Browser:
  def upload(file: dom.File, revision: String): Future[Either[String, Imported]] =
    val read = Promise[String]()
    val reader = new dom.FileReader()
    reader.onload = _ => read.success(reader.result.toString.dropWhile(_ != ',').drop(1))
    reader.onerror = _ => read.failure(new Exception("Couldn’t read that file."))
    reader.readAsDataURL(file)
    read.future.flatMap(data => Http.put[Imported]("/api/documents/" + revision, Upload(file.name, data).toJson))

  def zone: String = js.Dynamic.global.Intl.DateTimeFormat().resolvedOptions().timeZone.asInstanceOf[String]

  def supportsPush: Boolean = Pwa.Notifications.supported &&
    !js.isUndefined(dom.window.asInstanceOf[js.Dynamic].PushManager) && !dom.window.location.hostname.endsWith("localhost")

  def subscribe(): Future[Option[String]] =
    val sw = dom.window.navigator.asInstanceOf[js.Dynamic].serviceWorker
    val attempt = for
      allowed <- Pwa.Notifications.allow() if allowed
      key <- Http.get[String]("/api/key")
      reg <- sw.getRegistration().asInstanceOf[js.Promise[js.Dynamic]].toFuture
      sub <- reg.pushManager.subscribe(js.Dynamic.literal(userVisibleOnly = true, applicationServerKey = key.toOption.get))
        .asInstanceOf[js.Promise[js.Dynamic]].toFuture
    yield Option(sub.endpoint.asInstanceOf[String])
    attempt.recover(_ => None)
