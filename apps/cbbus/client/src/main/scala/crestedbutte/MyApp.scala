package crestedbutte

import org.scalajs.dom

object MyApp extends App {
  // platform/pwa's worker: the timetable opens offline, and new releases wait for "Update app".
  com.billding.platform.client.Pwa.Offline.register()
  crestedbutte.laminar.BusLocation.start()
  val appHolder = dom.document.getElementById("landing-message")
  appHolder.innerHTML = ""

  com.raquo.laminar.api.L.render(
    appHolder,
    RoutingStuff.app,
  )

  // Consume a shared link once. Reloads then recover the working draft instead
  // of re-importing the original itinerary over subsequent edits.
  val currentUrl = new dom.URL(dom.window.location.href)
  if (currentUrl.searchParams.has("plan")) {
    currentUrl.searchParams.delete("plan")
    currentUrl.searchParams.delete("add")
    dom.window.history.replaceState(dom.window.history.state, "", currentUrl.toString)
  }

}
