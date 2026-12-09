package com.billding.feasts

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** Hides the browser's tabs and address bar, for a tablet propped up in the kitchen; cook mode
  * does it by itself. The whole
  * page goes full screen, so moving between recipes and cook mode keeps it. Safari on iPad
  * only has the prefixed calls before 16.4. Not offered where it can't work (iPhone Safari) or
  * isn't needed (opened from the Home Screen, which already has no browser bars).
  */
object FullScreen:
  private def doc  = dom.document.asInstanceOf[js.Dynamic]
  private def root = dom.document.documentElement.asInstanceOf[js.Dynamic]

  private def has(o: js.Dynamic, name: String) = !js.isUndefined(o.selectDynamic(name))

  private def element: js.Dynamic =
    if has(doc, "fullscreenElement") then doc.fullscreenElement else doc.webkitFullscreenElement

  private def fromHomeScreen =
    dom.window.matchMedia("(display-mode: standalone)").matches ||
      dom.window.navigator.asInstanceOf[js.Dynamic].standalone.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false)

  val offered: Boolean =
    !fromHomeScreen && (doc.fullscreenEnabled.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false) ||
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

  // Whether cook mode turned it on, so closing cook mode turns it off only then.
  private var forCooking = false

  /** Cook mode opens from a tap, which is what browsers ask for before going full screen. Opened
    * any other way (a reload), the browser refuses and cooking carries on as it is.
    */
  def enterForCooking(): Unit =
    if offered && !on.now() then
      forCooking = true
      call(root, "requestFullscreen", "webkitRequestFullscreen")

  def leaveCooking(): Unit =
    if forCooking then
      forCooking = false
      if on.now() then call(doc, "exitFullscreen", "webkitExitFullscreen")

  def toggle(): Unit =
    forCooking = false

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
