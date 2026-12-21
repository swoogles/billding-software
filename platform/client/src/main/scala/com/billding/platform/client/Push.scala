package com.billding.platform.client

import org.scalajs.dom
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** The browser half of Web Push (platform/push's `WebPush` is the server half). The page asks for
  * permission and subscribes; the app's server stores the endpoint and later sends empty pushes to
  * it, which the service worker shows with the app's fixed `WebApp.PushNotice` wording.
  *
  * {{{
  * if Push.supported then Push.subscribe("/api/push/key").foreach {
  *   case Some(endpoint) => Http.put[...]("/api/push", ...)   // the app saves it for this person
  *   case None           => // refused, or the browser couldn't
  * }
  * }}}
  * On iPhone it works once the app is on the Home Screen (iOS 16.4+). Not on `*.localhost`: the
  * push services only talk to real origins.
  */
object Push:
  private def serviceWorker = dom.window.navigator.asInstanceOf[js.Dynamic].serviceWorker

  def supported: Boolean = Pwa.Notifications.supported &&
    !js.isUndefined(dom.window.asInstanceOf[js.Dynamic].PushManager) && !dom.window.location.hostname.endsWith("localhost")

  /** From a tap: asks for permission (once), then subscribes with the app's public key, fetched
    * as a JSON string from `keyPath`. The endpoint to save, or None if refused or it failed.
    */
  def subscribe(keyPath: String): Future[Option[String]] =
    val attempt = for
      allowed <- Pwa.Notifications.allow() if allowed
      key <- Http.get[String](keyPath)
      reg <- serviceWorker.getRegistration().asInstanceOf[js.Promise[js.Dynamic]].toFuture
      sub <- reg.pushManager.subscribe(js.Dynamic.literal(userVisibleOnly = true, applicationServerKey = key.toOption.get))
        .asInstanceOf[js.Promise[js.Dynamic]].toFuture
    yield Option(sub.endpoint.asInstanceOf[String])
    attempt.recover(_ => None)

  /** Drops this browser's subscription, if it has one. The app also forgets it on its server. */
  def unsubscribe(): Future[Unit] =
    if !supported then Future.unit
    else
      val attempt = for
        reg <- serviceWorker.getRegistration().asInstanceOf[js.Promise[js.Dynamic]].toFuture
        sub <- reg.pushManager.getSubscription().asInstanceOf[js.Promise[js.Dynamic]].toFuture
        _   <- if sub == null || js.isUndefined(sub) then Future.unit
               else sub.unsubscribe().asInstanceOf[js.Promise[Any]].toFuture.map(_ => ())
      yield ()
      attempt.recover(_ => ())
