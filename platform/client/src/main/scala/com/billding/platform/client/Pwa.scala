package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.scalajs.js

/** The browser half of `platform/pwa`'s WebApp: what every app's client calls. */
object Pwa:
  /** Lets the app open with no signal once installed. Skipped on localhost, where a saved copy
    * would only hide the change being worked on. A failure is logged; the app works without it.
    */
  def registerServiceWorker(): Unit =
    val sw = dom.window.navigator.asInstanceOf[js.Dynamic].serviceWorker
    if !js.isUndefined(sw) && !dom.window.location.hostname.endsWith("localhost") then
      sw.register("/sw.js").asInstanceOf[js.Promise[Any]].`then`[Unit](
        (_: Any) => (),
        (e: Any) => dom.console.warn(s"service worker: registration failed: $e"),
      )

  /** Opened from the Home Screen, so with no browser bars and no back button. */
  def installed: Boolean =
    dom.window.matchMedia("(display-mode: standalone)").matches ||
      dom.window.navigator.asInstanceOf[js.Dynamic].standalone.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false)

/** The way back to the list of every app (billdingsoftware.com). Every app behind sign-in answers
  * `/auth/apps` with a redirect there, so the link is the same in every app and on every domain.
  */
object AllApps:
  val Path = "/auth/apps"

  def link(mods: Modifier[HtmlElement]*): HtmlElement =
    a(href := Path, cls := "all-apps", title := "Every Billding Software app", "All apps", mods)
