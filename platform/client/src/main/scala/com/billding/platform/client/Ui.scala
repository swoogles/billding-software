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
    withWordmark(wordmark(name), extra*)

  /** For an app with its own router: `wordmark` is the app's own link home. */
  def withWordmark(wordmark: HtmlElement, extra: Modifier[HtmlElement]*): HtmlElement =
    bar(wordmark, Val(true), signedIn = true, extra)

  /** For a page that mustn't reload mid-edit: "Update app" waits until `canUpdate` is true. */
  def guarded(name: String, canUpdate: Signal[Boolean], extra: Modifier[HtmlElement]*): HtmlElement =
    bar(wordmark(name), canUpdate, signedIn = true, extra)

  /** For an app anyone can use without signing in (cb-bus, Embouteillage): no Sign out. */
  def public(name: String, canUpdate: Signal[Boolean] = Val(true))(extra: Modifier[HtmlElement]*): HtmlElement =
    bar(wordmark(name), canUpdate, signedIn = false, extra)

  private def wordmark(name: String): HtmlElement = a(href := "/", cls := "wordmark", icon, s" $name")

  private def bar(wordmark: HtmlElement, canUpdate: Signal[Boolean], signedIn: Boolean, extra: Seq[Modifier[HtmlElement]]): HtmlElement =
    headerTag(
      cls := "bar",
      wordmark,
      span(
        cls := "bar-links",
        Pwa.Offline.updateButton(canUpdate),
        extra,
        AllApps.link(cls := "link"),
        if signedIn then a(href := "/auth/logout", cls := "link", "Sign out") else emptyNode,
      ),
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

  /** A DELETE whose reply has no body (such as 204 No Content). */
  def remove(path: String): Future[Either[String, Unit]] = send(path, "DELETE", None)(_ => Right(()))

  private def call[A: JsonDecoder](path: String, method: String, body: Option[String]): Future[Either[String, A]] =
    send(path, method, body)(_.fromJson[A].left.map(_ => "The server's reply was odd. Reload and try again."))

  private def send[A](path: String, method: String, body: Option[String])(reply: String => Either[String, A]): Future[Either[String, A]] =
    val init = new dom.RequestInit {}
    init.method = method.asInstanceOf[dom.HttpMethod]
    body.foreach { b =>
      init.headers = js.Dictionary("Content-Type" -> "application/json")
      init.body = b
    }
    dom.fetch(path, init).toFuture
      .flatMap(r => r.text().toFuture.map(text => (r.ok, r.status, text)))
      .map { (ok, status, text) =>
        if ok then reply(text)
        else Left(text.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse(s"Something went wrong ($status)."))
      }
      .recover(_ => Left("Could not reach the server. Check your connection and try again."))
