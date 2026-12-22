package com.billding.platform.client

import org.scalajs.dom
import zio.json.*
import zio.json.ast.Json

import scala.collection.mutable
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js

/** An MCP Apps view's side of the conversation with the AI app showing it: JSON-RPC 2.0 over
  * `postMessage` with the host window (https://github.com/modelcontextprotocol/ext-apps, spec
  * 2026-01-26). The page itself is platform/hosting's `AppView.page`.
  *
  * Messages are converted to and from `zio.json` ASTs at the boundary, so everything past
  * this class is typed.
  *
  * {{{
  * val host = AgentHost()
  * host.onToolResult { content => ... }          // what the tool that opened the view returned
  * host.start("cbbus-next-bus", "inline")        // the handshake, then the view's size as it changes
  * }}}
  */
final class AgentHost(host: dom.Window = dom.window.parent):
  private var nextId = 1
  private val pending = mutable.Map.empty[Int, Promise[Json]]
  private val listeners = mutable.Map.empty[String, List[Json => Unit]]

  dom.window.addEventListener("message", (event: dom.MessageEvent) => receive(event))

  /** The handshake. The host sends nothing before it; after it, hosts size the view from the sizes
    * this reports. `displayModes`: "inline", "fullscreen".
    */
  def start(name: String, displayModes: String*): Future[Unit] =
    request(
      "ui/initialize",
      Json.Obj(
        "appCapabilities" -> Json.Obj("availableDisplayModes" -> Json.Arr(displayModes.map(Json.Str(_))*)),
        "appInfo"         -> Json.Obj("name" -> Json.Str(name), "version" -> Json.Str("1.0.0")),
        "protocolVersion" -> Json.Str("2026-01-26"),
      ),
    ).map { _ =>
      notify("ui/notifications/initialized", Json.Obj())
      reportSize() // only after the handshake, as the spec requires
    }

  /** The structured content of the tool result this view was opened for (null when it has none). */
  def onToolResult(handler: Json => Unit): Unit =
    onNotification("ui/notifications/tool-result")(params => handler(AgentHost.structured(params).getOrElse(Json.Null)))

  /** Calls one of the app's own tools; its structured content, if it has any. */
  def callTool(name: String, arguments: Json.Obj = Json.Obj()): Future[Option[Json]] =
    request("tools/call", Json.Obj("name" -> Json.Str(name), "arguments" -> arguments)).map(AgentHost.structured)

  /** A sandboxed view can't navigate, so the host opens the link. */
  def openLink(url: String): Unit = request("ui/open-link", Json.Obj("url" -> Json.Str(url))): Unit

  /** Hosts size a flexible view from these notifications (spec: Container Dimensions). The body
    * is observed because its height follows the content; the root element's follows the frame.
    */
  private def reportSize(): Unit =
    var last = (0, 0)
    val observer = new dom.ResizeObserver((_, _) =>
      val element = dom.document.documentElement
      val size = (element.scrollWidth, element.scrollHeight)
      if size != last then
        last = size
        notify("ui/notifications/size-changed", Json.Obj("width" -> Json.Num(size._1), "height" -> Json.Num(size._2)))
    )
    observer.observe(dom.document.body)

  /** Send a request and complete with its `result`, or fail with its `error`. */
  def request(method: String, params: Json.Obj): Future[Json] =
    val id = nextId
    nextId += 1
    val promise = Promise[Json]()
    pending(id) = promise
    send(Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(id), "method" -> Json.Str(method), "params" -> params))
    promise.future

  def notify(method: String, params: Json.Obj): Unit =
    send(Json.Obj("jsonrpc" -> Json.Str("2.0"), "method" -> Json.Str(method), "params" -> params))

  def onNotification(method: String)(handler: Json => Unit): Unit =
    listeners(method) = handler :: listeners.getOrElse(method, Nil)

  private def send(message: Json.Obj): Unit =
    host.postMessage(js.JSON.parse(message.toJson), "*")

  private def receive(event: dom.MessageEvent): Unit =
    // Only the host may talk to the view.
    if event.source == host then
      js.JSON.stringify(event.data.asInstanceOf[js.Any]).fromJson[Json].toOption.flatMap(_.asObject).foreach { message =>
        val method = message.get("method").flatMap(_.asString)
        val id = message.get("id").flatMap(_.asNumber).map(_.value.intValue)
        (method, id) match
          case (None, Some(responseId)) =>
            pending.remove(responseId).foreach { promise =>
              message.get("error") match
                case Some(error) =>
                  val text = error.asObject.flatMap(_.get("message")).flatMap(_.asString).getOrElse(error.toJson)
                  promise.failure(new Exception(text))
                case None => promise.success(message.get("result").getOrElse(Json.Null))
            }
          case (Some(name), None) =>
            val params = message.get("params").getOrElse(Json.Obj())
            listeners.getOrElse(name, Nil).foreach(_(params))
          case _ => () // A request from the host: this view offers none.
      }

object AgentHost:
  /** Where the page is drawn: `AppView.page`'s `#app`. */
  def root: dom.Element = dom.document.getElementById("app")

  /** One of the `data-` values the server put on the page: `data("app-url")`. */
  def data(name: String): Option[String] = Option(root.getAttribute(s"data-$name"))

  /** The app's public URL, with no slash at the end. */
  def appUrl: String = data("app-url").getOrElse(dom.document.baseURI).stripSuffix("/")

  private[client] def structured(result: Json): Option[Json] = result.asObject.flatMap(_.get("structuredContent"))
