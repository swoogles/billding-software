package co.wtf.openspaces.services

import co.wtf.openspaces.AppState
import co.wtf.openspaces.location.LocationAction
import com.billding.platform.client.Geolocation
import org.scalajs.dom

/** Location sharing: the device's readings (platform `Geolocation`) sent over the socket as the
  * person moves, until they stop or the server says their sharing ran out.
  */
object GeolocationService:
  private var stopWatching: () => Unit = () => ()

  def isAvailable: Boolean = Geolocation.available

  /** Starts sharing: every reading goes to `onLocationUpdate`, the first as StartSharing. */
  def startSharing(onLocationUpdate: LocationAction => Unit): Unit =
    stopWatching()
    sentFirst = false
    stopWatching = Geolocation.watch(
      onFix = fix => onLocationUpdate(action(fix)),
      onError = problem =>
        dom.console.error(s"Geolocation: ${problem.reason}")
        if problem.denied then stopSharing(),
    )
    AppState.locationSharingEnabled.set(true)

  def stopSharing(): Unit =
    stopWatching()
    stopWatching = () => ()
    AppState.locationSharingEnabled.set(false)
    AppState.locationExpiresAt.set(None)

  def toggleSharing(onLocationUpdate: LocationAction => Unit, onStop: => Unit): Unit =
    if AppState.locationSharingEnabled.now() then
      stopSharing()
      onStop
    else startSharing(onLocationUpdate)

  private var sentFirst = false

  private def action(fix: Geolocation.Fix): LocationAction =
    val person = AppState.name.now()
    if !sentFirst then
      sentFirst = true
      LocationAction.StartSharing(person = person, latitude = fix.latitude, longitude = fix.longitude, accuracy = fix.accuracy)
    else LocationAction.UpdateLocation(person = person, latitude = fix.latitude, longitude = fix.longitude, accuracy = fix.accuracy)
