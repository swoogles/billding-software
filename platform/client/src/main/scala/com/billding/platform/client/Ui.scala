package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** The bar across the top of every app (styled by platform/pwa's /platform.css): the app's icon
  * and name, then "Update app" when a release is waiting, the way back to every app, anything
  * the app adds, and Sign out.
  */
object AppBar:
  /** `home` is where the wordmark goes; `extra` sits just before "All apps". */
  def apply(name: String, extra: Modifier[HtmlElement]*): HtmlElement =
    withWordmark(a(href := "/", cls := "wordmark", icon, s" $name"), extra*)

  /** For an app with its own router: `wordmark` is the app's own link home. */
  def withWordmark(wordmark: HtmlElement, extra: Modifier[HtmlElement]*): HtmlElement =
    bar(wordmark, Val(true), extra)

  /** For a page that mustn't reload mid-edit: "Update app" waits until `canUpdate` is true. */
  def guarded(name: String, canUpdate: Signal[Boolean], extra: Modifier[HtmlElement]*): HtmlElement =
    bar(a(href := "/", cls := "wordmark", icon, s" $name"), canUpdate, extra)

  private def bar(wordmark: HtmlElement, canUpdate: Signal[Boolean], extra: Seq[Modifier[HtmlElement]]): HtmlElement =
    headerTag(
      cls := "bar",
      wordmark,
      span(cls := "bar-links", Pwa.Offline.updateButton(canUpdate), extra, AllApps.link(cls := "link"), a(href := "/auth/logout", cls := "link", "Sign out")),
    )

  def icon: HtmlElement = img(src := "/icon.svg", alt := "", widthAttr := 26, heightAttr := 26)

/** JSON to and from the app's own API. Errors come back as words for the person using the app:
  * the server's `{"error": "..."}` when it sent one, otherwise a plain description.
  */
object Http:
  def get[A: JsonDecoder](path: String): Future[Either[String, A]] = call(path, "GET", None)

  def post[A: JsonDecoder](path: String, body: String): Future[Either[String, A]] = call(path, "POST", Some(body))

  def put[A: JsonDecoder](path: String, body: String): Future[Either[String, A]] = call(path, "PUT", Some(body))

  def delete[A: JsonDecoder](path: String): Future[Either[String, A]] = call(path, "DELETE", None)

  private def call[A: JsonDecoder](path: String, method: String, body: Option[String]): Future[Either[String, A]] =
    val init = new dom.RequestInit {}
    init.method = method.asInstanceOf[dom.HttpMethod]
    body.foreach { b =>
      init.headers = js.Dictionary("Content-Type" -> "application/json")
      init.body = b
    }
    dom.fetch(path, init).toFuture
      .flatMap(r => r.text().toFuture.map(text => (r.ok, r.status, text)))
      .map { (ok, status, text) =>
        if ok then text.fromJson[A].left.map(_ => "The server's reply was odd. Reload and try again.")
        else Left(text.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse(s"Something went wrong ($status)."))
      }
      .recover(_ => Left("Could not reach the server. Check your connection and try again."))
