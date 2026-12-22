package com.billding.help

import com.billding.platform.client.{Files, Http, Push}
import org.scalajs.dom
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import zio.json.*

object Browser:
  def upload(file: dom.File, revision: String): Future[Either[String, Imported]] =
    Files.base64(file).flatMap(data => Http.put[Imported]("/api/documents/" + revision, Upload(file.name, data).toJson))

  def zone: String = js.Dynamic.global.Intl.DateTimeFormat().resolvedOptions().timeZone.asInstanceOf[String]

  def supportsPush: Boolean = Push.supported

  def subscribe(): Future[Option[String]] = Push.subscribe("/api/key")
