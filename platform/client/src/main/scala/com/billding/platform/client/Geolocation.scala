package com.billding.platform.client

import org.scalajs.dom

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** Where this device is, from the browser's location API, for pages that ask (cb-bus's nearest
  * stop and its bus tracker, OpenSpaces' location sharing). Each call needs the person's
  * permission, which the browser asks for the first time.
  */
object Geolocation:
  /** A reading: degrees, how far off it may be in metres, and when it was taken (ms since epoch). */
  final case class Fix(latitude: Double, longitude: Double, accuracy: Double, at: Double)

  /** Why there's no reading, worded for the person; `denied` when they've said no, so asking
    * again is pointless.
    */
  final case class Unavailable(reason: String, denied: Boolean = false) extends Exception(reason)

  private def api: Option[dom.Geolocation] =
    Option(dom.window.navigator.asInstanceOf[js.Dynamic].geolocation)
      .filterNot(js.isUndefined)
      .map(_.asInstanceOf[dom.Geolocation])

  def available: Boolean = api.isDefined

  /** "granted", "denied", "prompt" (not asked yet), or "unknown" where the browser won't say. */
  def permission(using ExecutionContext): Future[String] =
    val permissions = dom.window.navigator.asInstanceOf[js.Dynamic].permissions
    if js.isUndefined(permissions) then Future.successful("unknown")
    else
      permissions.query(js.Dynamic.literal(name = "geolocation")).asInstanceOf[js.Promise[js.Dynamic]].toFuture
        .map(_.state.asInstanceOf[String])
        .recover(_ => "unknown")

  private def options(highAccuracy: Boolean, timeoutMs: Int, maxAgeMs: Int) =
    js.Dynamic.literal(enableHighAccuracy = highAccuracy, timeout = timeoutMs, maximumAge = maxAgeMs).asInstanceOf[dom.PositionOptions]

  private def fix(p: dom.Position) = Fix(p.coords.latitude, p.coords.longitude, p.coords.accuracy, p.timestamp)

  private def unavailable(e: dom.PositionError): Unavailable = e.code match
    case 1 => Unavailable("Location permission is off for this site.", denied = true)
    case 3 => Unavailable("Finding your location took too long.")
    case _ => Unavailable("Your location isn't available right now.")

  /** One reading, fresh by default. Fails with [[Unavailable]]. */
  def here(highAccuracy: Boolean = true, timeoutMs: Int = 15000, maxAgeMs: Int = 0): Future[Fix] =
    api match
      case None => Future.failed(Unavailable("This browser can't share its location."))
      case Some(gps) =>
        val result = Promise[Fix]()
        gps.getCurrentPosition(p => result.trySuccess(fix(p)), e => result.tryFailure(unavailable(e)),
          options(highAccuracy, timeoutMs, maxAgeMs))
        result.future

  /** Every reading as the device moves, until the returned function is called. */
  def watch(
      onFix: Fix => Unit,
      onError: Unavailable => Unit = _ => (),
      highAccuracy: Boolean = true,
      timeoutMs: Int = 30000,
      maxAgeMs: Int = 60000,
  ): () => Unit =
    api match
      case None =>
        onError(Unavailable("This browser can't share its location."))
        () => ()
      case Some(gps) =>
        val id = gps.watchPosition(p => onFix(fix(p)), e => onError(unavailable(e)), options(highAccuracy, timeoutMs, maxAgeMs))
        () => gps.clearWatch(id)
