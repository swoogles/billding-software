package com.billding.help

import com.billding.platform.client.{Http, Push}
import org.scalajs.dom
import scala.concurrent.{Future, Promise}
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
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

  def supportsPush: Boolean = Push.supported

  def subscribe(): Future[Option[String]] = Push.subscribe("/api/key")
