package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** Hides the browser's tabs and address bar, from a button or for as long as one screen is open
  * (Feasts' cook mode, on a tablet propped up in the kitchen). The whole page goes full screen, so
  * moving between the app's screens keeps it. Safari on iPad only has the prefixed calls before 16.4. Not offered where it can't work (iPhone Safari) or
  * isn't needed (opened from the Home Screen, which already has no browser bars).
  */
object FullScreen:
  private def doc  = dom.document.asInstanceOf[js.Dynamic]
  private def root = dom.document.documentElement.asInstanceOf[js.Dynamic]

  private def has(o: js.Dynamic, name: String) = !js.isUndefined(o.selectDynamic(name))

  private def element: js.Dynamic =
    if has(doc, "fullscreenElement") then doc.fullscreenElement else doc.webkitFullscreenElement

  val offered: Boolean =
    !Pwa.installed && (doc.fullscreenEnabled.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false) ||
      doc.webkitFullscreenEnabled.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false))

  val on: Var[Boolean] = Var(false)

  private def sync(): Unit = on.set(!js.isUndefined(element) && element != null)
  for e <- List("fullscreenchange", "webkitfullscreenchange") do dom.document.addEventListener(e, (_: dom.Event) => sync())

  private def call(target: js.Dynamic, names: String*): Unit =
    names.find(has(target, _)).foreach { n =>
      val result = target.applyDynamic(n)()
      // The standard calls return a promise; a refusal shouldn't surface as an uncaught error.
      if !js.isUndefined(result) && result != null && has(result, "then") then
        result.asInstanceOf[js.Promise[Any]].`then`[Unit]((_: Any) => (), (e: Any) => dom.console.warn(s"full screen: refused: $e"))
    }

  // Whether `enter` turned it on, so `leave` turns it off only then.
  private var entered = false

  /** For a screen that wants the whole display while it's open. Browsers ask for a tap first, so
    * a screen opened any other way (a reload) is refused and carries on as it is.
    */
  def enter(): Unit =
    if offered && !on.now() then
      entered = true
      call(root, "requestFullscreen", "webkitRequestFullscreen")

  /** Undoes `enter`; full screen that someone chose themselves stays. */
  def leave(): Unit =
    if entered then
      entered = false
      if on.now() then call(doc, "exitFullscreen", "webkitExitFullscreen")

  def toggle(): Unit =
    entered = false
    if on.now() then call(doc, "exitFullscreen", "webkitExitFullscreen")
    else call(root, "requestFullscreen", "webkitRequestFullscreen")

  def button(classes: String): Node =
    if !offered then emptyNode
    else
      com.raquo.laminar.api.L.button(
        typ := "button", cls := classes,
        aria.pressed <-- on.signal.map(b => if b then "true" else "false"),
        child.text <-- on.signal.map(b => if b then "Exit full screen" else "Full screen"),
        onClick --> (_ => toggle()),
      )
