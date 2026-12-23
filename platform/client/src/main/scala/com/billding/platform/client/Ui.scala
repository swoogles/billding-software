package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** The bar across the top of every app (styled by platform/pwa's /platform.css): the app's icon
  * and name, then the app's [[Settings]] gear (when it passes one among `extra`), Share, "Update
  * app" when a release is waiting, anything else the app adds, the way back to every app, and
  * Sign out. Round icon buttons an app adds take `cls := "bar-icon"` to match.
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
    bar(wordmark(name), canUpdate, Val(false), signInOffered = false, extra)

  /** For a signed-in app that visitors can read too (HostedApp.openToVisitors): Sign in until
    * `signedIn` says otherwise, then Sign out.
    */
  def visitors(name: String, signedIn: Signal[Boolean], extra: Modifier[HtmlElement]*): HtmlElement =
    bar(wordmark(name), Val(true), signedIn, signInOffered = true, extra)

  /** For apps that put sign-in and sign-out in Settings. All apps stays in the bar. */
  def compact(name: String, settings: Settings): HtmlElement =
    frame(wordmark(name), Val(true), Seq(settings))

  private def wordmark(name: String): HtmlElement = a(href := "/", cls := "wordmark", icon, s" $name")

  private def bar(wordmark: HtmlElement, canUpdate: Signal[Boolean], signedIn: Boolean, extra: Seq[Modifier[HtmlElement]]): HtmlElement =
    bar(wordmark, canUpdate, Val(signedIn), signInOffered = false, extra)

  private def bar(
    wordmark: HtmlElement, canUpdate: Signal[Boolean], signedIn: Signal[Boolean], signInOffered: Boolean, extra: Seq[Modifier[HtmlElement]],
  ): HtmlElement =
    frame(wordmark, canUpdate, extra,
      child <-- signedIn.map {
        case true                   => SignOut.link(cls := "link", "Sign out")
        case false if signInOffered => a(href := SignIn.href, cls := "link", "Sign in")
        case false                  => emptyNode
      },
    )

  private def frame(
    wordmark: HtmlElement, canUpdate: Signal[Boolean], extra: Seq[Modifier[HtmlElement]], links: Modifier[HtmlElement]*,
  ): HtmlElement =
    // An app's Settings goes first, right after its name; everything else it adds comes later.
    val settings = extra.collect { case s: Settings => s }
    headerTag(
      cls := "bar",
      wordmark,
      span(
        cls := "bar-links",
        settings.map(_.button),
        ShareApp.button,
        Pwa.Offline.updateButton(canUpdate),
        extra.filterNot(_.isInstanceOf[Settings]),
        AllApps.link(),
        links,
      ),
    )

  def icon: HtmlElement = img(src := "/icon.svg", alt := "", widthAttr := 26, heightAttr := 26)

/** Signing out, after asking: it signs the person out of every app on this device, and getting
  * back means signing in again, so there's nothing to undo.
  */
object SignOut:
  val Path = "/auth/logout"

  def ask(): Unit =
    Dialog.confirm("Sign out?", yes = "Sign out", message = "You'll be signed out of every Billding app on this device.")(
      dom.window.location.href = Path
    )

  /** A link that asks first (and still works as a plain link with no script). */
  def link(mods: Modifier[HtmlElement]*): HtmlElement =
    a(href := Path, onClick.preventDefault --> (_ => ask()), mods)

/** The way to sign in from a page that visitors can read: the gate signs the person in and comes
  * back to where they were.
  */
object SignIn:
  def href: String =
    val here = dom.window.location.pathname + dom.window.location.search + dom.window.location.hash
    "/auth/signin?return=" + js.URIUtils.encodeURIComponent(here)

/** Share a link through the phone's share sheet, or copy it where there's none. */
object ShareApp:
  def button: HtmlElement =
    link("Share a link to this app", dom.document.title, dom.window.location.origin + "/")

  def link(label: String, shareTitle: => String, url: => String): HtmlElement =
    val copied = Var(false)
    val bt = com.raquo.laminar.api.L.button
    bt(
      tpe := "button",
      cls := "bar-icon share-app",
      title := label,
      aria.label := label,
      Svg.share,
      child.maybe <-- copied.signal.map(Option.when(_)(span(cls := "share-app-copied", role := "status", "Link copied"))),
      onClick --> (_ => share(shareTitle, url, copied)),
    )

  private def share(title: String, url: String, copied: Var[Boolean]): Unit =
    if Share.supported then Share.sheet(title, url)
    else
      Share.copyOrShow(url).foreach { done =>
        if done then
          copied.set(true)
          js.timers.setTimeout(2000)(copied.set(false)): Unit
      }

  /** The share mark people know from phones: a box with an arrow coming up out of it. */
  private object Svg:
    import com.raquo.laminar.api.L.svg as s
    def share: SvgElement =
      s.svg(
        s.viewBox := "0 0 24 24", s.width := "22", s.height := "22", s.fill := "none", s.stroke := "currentColor",
        s.strokeWidth := "2", s.strokeLineCap := "round", s.strokeLineJoin := "round", aria.hidden := true,
        s.path(s.d := "M12 3v12"),
        s.path(s.d := "M7.5 7.5 12 3l4.5 4.5"),
        s.path(s.d := "M8 10H6a1 1 0 0 0-1 1v9a1 1 0 0 0 1 1h12a1 1 0 0 0 1-1v-9a1 1 0 0 0-1-1h-2"),
      )

/** JSON to and from the app's own API. Errors come back as words for the person using the app:
  * the server's `{"error": "..."}` when it sent one, otherwise a plain description.
  */
object Http:
  def get[A: JsonDecoder](path: String): Future[Either[String, A]] = call(path, "GET", None)

  /** A GET for something that's known to have changed (a live update said so): tried again after 3,
    * 6 and 12 seconds if it fails, so one lost request doesn't leave the old thing on screen.
    */
  def catchUp[A: JsonDecoder](path: String, wait: Int = 3000)(f: A => Unit): Unit =
    get[A](path).foreach {
      case Right(a)                => f(a)
      case Left(_) if wait < 20000 => dom.window.setTimeout(() => catchUp(path, wait * 2)(f), wait): Unit
      case Left(_)                 => ()
    }

  def post[A: JsonDecoder](path: String, body: String): Future[Either[String, A]] = call(path, "POST", Some(body))

  def put[A: JsonDecoder](path: String, body: String): Future[Either[String, A]] = call(path, "PUT", Some(body))

  def delete[A: JsonDecoder](path: String): Future[Either[String, A]] = call(path, "DELETE", None)

  /** A DELETE whose reply has no body (such as 204 No Content). */
  def remove(path: String): Future[Either[String, Unit]] = send(path, "DELETE", None)(_ => Right(()))

  /** A POST with no body either way (an action such as restore, answered 204 No Content). */
  def act(path: String): Future[Either[String, Unit]] = send(path, "POST", None)(_ => Right(()))

  /** Photos, recordings and other files, with whatever else the form says. */
  def postForm[A: JsonDecoder](path: String, form: dom.FormData): Future[Either[String, A]] = send(path, "POST", Some(form))(odd(_))

  /** Any other request, when only whether it worked matters. */
  def run(method: String, path: String, body: Option[String] = None): Future[Either[String, Unit]] = send(path, method, body)(_ => Right(()))

  /** A GET or PUT for a page visitors can read: `None` when the server says to sign in first (401). */
  def getIfSignedIn[A: JsonDecoder](path: String): Future[Either[String, Option[A]]] = unlessSignedOut(path, "GET", None)

  def putIfSignedIn[A: JsonDecoder](path: String, body: String): Future[Either[String, Option[A]]] = unlessSignedOut(path, "PUT", Some(body))

  private def unlessSignedOut[A: JsonDecoder](path: String, method: String, body: Option[String]): Future[Either[String, Option[A]]] =
    exchange(path, method, body)(odd(_).map(Some(_)), status => Option.when(status == 401)(Right(None)))

  private def call[A: JsonDecoder](path: String, method: String, body: Option[String]): Future[Either[String, A]] =
    send(path, method, body)(odd(_))

  /** A reply from the app's own server, for code that makes its own requests: what `get` and the
    * others do with a reply, so an old page that can't read it updates itself the same way.
    */
  def read[A: JsonDecoder](text: String): Either[String, A] = odd(text)

  // A reply this page can't read: almost always the page is an older release than the server,
  // so it updates itself and reloads, once; a second time soon after, it says so instead.
  private def odd[A: JsonDecoder](text: String): Either[String, A] =
    text.fromJson[A].left.map { _ =>
      if Pwa.Offline.catchUp() then "Updating to the latest version of the app…"
      else "The server's reply was odd. Close the app fully, reopen it and try again."
    }

  private def send[A](path: String, method: String, body: Option[String | dom.FormData])(reply: String => Either[String, A]): Future[Either[String, A]] =
    exchange(path, method, body)(reply, _ => None)

  /** `instead` may answer a failure status itself; otherwise it's the server's words. */
  private def exchange[A](path: String, method: String, body: Option[String | dom.FormData])(
    reply: String => Either[String, A], instead: Int => Option[Either[String, A]],
  ): Future[Either[String, A]] =
    val init = new dom.RequestInit {}
    init.method = method.asInstanceOf[dom.HttpMethod]
    body.foreach {
      case json: String =>
        init.headers = js.Dictionary("Content-Type" -> "application/json")
        init.body = json
      case form: dom.FormData => init.body = form // the browser says what it is, boundary and all
    }
    dom.fetch(path, init).toFuture
      .flatMap(r => r.text().toFuture.map(text => (r.ok, r.status, text)))
      .map { (ok, status, text) =>
        if ok then reply(text)
        else instead(status).getOrElse(
          Left(text.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse(s"Something went wrong ($status)."))
        )
      }
      .recover(_ => Left("Could not reach the server. Check your connection and try again."))
