package crestedbutte.laminar

import com.raquo.laminar.api.L.*
import com.billding.time.WallTime
import crestedbutte.*
import org.scalajs.dom
import scala.scalajs.js
import crestedbutte.pwa.Persistence

object StopPicker {
  def region(stop: Location): String = stop match {
    case Location.MountaineerSquare => "Mt. Crested Butte"
    case Location.FourWayUphill | Location.FourwayGunnison | Location.Riverbend => "Crested Butte"
    case Location.BrushCreek | Location.Riverland | Location.CBSouth | Location.Almont |
         Location.OhioCreek | Location.TallTexan => "Along the valley"
    case _ => "Gunnison"
  }

  def matches(stop: Location, query: String): Boolean =
    s"${stop.name} ${stop.altName} ${region(stop)}".toLowerCase.contains(query.trim.toLowerCase)

  def apply(locations: Seq[Location], db: Persistence, initial: Option[Location], now: Signal[WallTime],
            reachable: (Location, Location, WallTime) => Boolean,
            choose: (Location, Location) => Unit, hasSaved: Signal[Boolean],
            loadSaved: () => Unit, cancel: () => Unit, canCancel: Boolean): HtmlElement = {
    val origin = Var(initial)
    val query = Var("")
    val finding = Var(false)
    val notice = Var("")
    var automatic = initial.isEmpty
    def useStop(closest: Location, km: Double, accuracy: Double): Unit = {
      automatic = false
      val distance = if (km < 1) s"${math.round(km * 1000)} m" else f"$km%.1f km"
      val selected = locations.find(_.matches(closest)).getOrElse(closest)
      query.set("")
      origin.set(Some(selected))
      notice.set(s"Nearest stop • $distance straight line. GPS accuracy ±${math.ceil(accuracy).toInt} m.")
    }

    def findStop(): Unit = {
      automatic = false
      val gps = dom.window.navigator.geolocation
      if (gps == null) notice.set("Location unavailable. Choose a stop below.")
      else {
        finding.set(true)
        notice.set("Finding the nearest stop…")
        gps.getCurrentPosition(
          position => {
            if (finding.now() && origin.now().isEmpty) {
              val coords = position.coords
              val (closest, km) = RtaStops.nearest(GpsCoordinates(coords.latitude, coords.longitude))
              useStop(closest, km, coords.accuracy)
            }
            finding.set(false)
          },
          _ => {
            if (finding.now()) notice.set("Couldn’t get your location. Check permissions or select a stop.")
            finding.set(false)
          },
          js.Dynamic.literal(enableHighAccuracy = true, maximumAge = 0, timeout = 15000).asInstanceOf[dom.PositionOptions],
        )
      }
    }
    val favorites = Var(db.stopPreferences("stops:favorites"))
    val recent = db.stopPreferences("stops:recent")
    val groups = query.signal.combineWith(favorites.signal).map { case (q, starred) =>
      val found = locations.filter(matches(_, q))
      if (q.trim.nonEmpty) Seq("Search results" -> found)
      else {
        val preferred = found.filter(starred.contains)
        val recentStops = recent.filter(s => found.contains(s) && !preferred.contains(s))
        val remaining = found.filterNot(s => preferred.contains(s) || recentStops.contains(s))
        Seq("Favorites" -> preferred, "Recent stops" -> recentStops) ++
          Seq("Mt. Crested Butte", "Crested Butte", "Along the valley", "Gunnison")
            .map(name => name -> remaining.filter(region(_) == name))
      }
    }
    div(cls := "stop-picker",
      BusLocation.nearest.signal --> Observer[Option[(Location, Double, Double, Double)]] { latest =>
        latest.foreach { case (stop, distance, accuracy, at) =>
          if (automatic && origin.now().isEmpty && query.now().isEmpty && js.Date.now() - at < 120000)
            useStop(stop, distance, accuracy)
        }
      },
      div(cls := "selector-toolbar",
        button(cls := "text-button", "Saved trips",
          display <-- hasSaved.map(has => if (has) "inline-flex" else "none"),
          onClick --> Observer { _ => loadSaved() }),
        Option.when(canCancel)(button(cls := "text-button", "Cancel", onClick --> Observer { _ => cancel() }))),
      h2(child.text <-- origin.signal.map(o => if (o.isDefined) "Select your destination" else "Select your origin")),
      child <-- origin.signal.map {
        case Some(stop) => div(cls := "selected-origin",
          span(s"From: ${stop.name}"),
          button(cls := "text-button", "Change", onClick --> Observer { _ => origin.set(None); query.set(""); notice.set("") }))
        case None => div(
          div(cls := "location-actions",
            button(cls := "text-button", "Use my location", disabled <-- finding.signal,
              onClick --> Observer { _ => findStop() }),
            a(href := BusLocation.settings, "Share with agents")),
          p(cls := "muted", "Nearest stop lookup stays on this device. Tap ☆ to keep a favorite."))

      },
      p(cls := "muted", role := "status", child.text <-- notice.signal),
      input(cls := "stop-search", typ := "search", aria.label := "Search stops or landmarks",
        placeholder := "Search stops or landmarks", value <-- query.signal,
        onInput.mapToValue --> query.writer),
      child <-- groups.map { sections =>
        if (sections.forall(_._2.isEmpty)) p(role := "status", "No stops match. Try a stop, landmark or town.")
        else div(sections.filter(_._2.nonEmpty).map { case (name, stops) =>
          div(cls := "stop-group", h3(name),
            stops.map { stop =>
              val unavailable = origin.signal.combineWith(now).map {
                case (Some(start), time) if start != stop => !reachable(start, stop, time)
                case _ => false
              }
              div(cls := "stop-row",
                button(cls := "stop-choice",
                  idAttr := s"stop-btn-${stop.name.replace(" ", "-")}",
                  disabled <-- unavailable,
                  cls.toggle("selected-starting-point") <-- origin.signal.map(_.contains(stop)),
                  span(cls := "stop-name", stop.name),
                  Option.when(stop.altName.nonEmpty)(span(cls := "stop-subtitle", stop.altName.stripPrefix("(").stripSuffix(")"))),
                  child <-- unavailable.map(u => if (u) span(cls := "stop-unavailable", "No direct departure for this trip") else emptyNode),
                  onClick --> Observer { _ =>
                    automatic = false
                    finding.set(false)
                    notice.set("")
                    origin.now() match {
                      case None => origin.set(Some(stop)); query.set("")
                      case Some(start) if start == stop => origin.set(None); query.set("")
                      case Some(start) => choose(start, stop)
                    }
                  }),
                button(cls := "favorite-stop",
                  aria.label <-- favorites.signal.map(f => s"${if (f.contains(stop)) "Unfavorite" else "Favorite"} ${stop.name}"),
                  aria.pressed <-- favorites.signal.map(_.contains(stop).toString),
                  child.text <-- favorites.signal.map(f => if (f.contains(stop)) "★" else "☆"),
                  onClick --> Observer { _ =>
                    favorites.update(f => if (f.contains(stop)) f.filterNot(_ == stop) else f :+ stop)
                    db.saveStopPreferences("stops:favorites", favorites.now())
                  }),
              )
            })
        })
      },
    )
  }
}
