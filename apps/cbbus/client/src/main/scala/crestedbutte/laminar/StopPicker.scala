package crestedbutte.laminar

import com.billding.platform.text.*
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.*
import com.billding.time.WallTime
import crestedbutte.*
import org.scalajs.dom
import scala.scalajs.js
import crestedbutte.pwa.Persistence
import com.billding.platform.client.{Button, Card, Geolocation, Pwa, Text}
import scala.concurrent.ExecutionContext.Implicits.global

object StopPicker {
  def region(stop: Location): String = stop match {
    case Location.MountaineerSquare => "Mt. Crested Butte"
    case Location.FourWayUphill | Location.FourwayGunnison | Location.Riverbend => "Crested Butte"
    case Location.BrushCreek | Location.Riverland | Location.CBSouth | Location.Almont |
         Location.OhioCreek | Location.TallTexan => "Along the valley"
    case _ => "Gunnison"
  }

  def matches(stop: Location, query: String): Boolean =
    Search.phrase(query)(s"${stop.name} ${stop.altName} ${region(stop)}")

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
      if (!Geolocation.available) notice.set("Location unavailable. Choose a stop below.")
      else {
        finding.set(true)
        notice.set("Finding the nearest stop…")
        Geolocation.here().onComplete {
          case scala.util.Success(fix) =>
            if (finding.now() && origin.now().isEmpty) {
              val (closest, km) = RtaStops.nearest(GpsCoordinates(fix.latitude, fix.longitude))
              useStop(closest, km, fix.accuracy)
            }
            finding.set(false)
          case scala.util.Failure(_) =>
            if (finding.now()) notice.set("Couldn’t get your location. Check permissions or select a stop.")
            finding.set(false)
        }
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
    div(
      BusLocation.nearest.signal --> Observer[Option[(Location, Double, Double, Double)]] { latest =>
        latest.foreach { case (stop, distance, accuracy, at) =>
          if (automatic && origin.now().isEmpty && query.now().isEmpty && js.Date.now() - at < 120000)
            useStop(stop, distance, accuracy)
        }
      },
      div(cls := tw"flex justify-end gap-4",
        Button.quiet("Saved trips", cls := tw"min-h-11",
          display <-- hasSaved.map(has => if (has) "inline-flex" else "none"),
          onClick --> Observer { _ => loadSaved() }),
        Option.when(canCancel)(Button.quiet("Cancel", cls := tw"min-h-11", onClick --> Observer { _ => cancel() }))),
      h1(child.text <-- origin.signal.map(o => if (o.isDefined) "Select your destination" else "Select your origin")),
      child <-- origin.signal.map {
        case Some(stop) => Card(cls := "on selected-origin", cls := tw"flex items-center justify-between gap-3",
          span(s"From: ${stop.name}"),
          Button.quiet("Change", cls := tw"min-h-11", onClick --> Observer { _ => origin.set(None); query.set(""); notice.set("") }))
        case None => div(
          div(cls := tw"flex flex-wrap items-center gap-x-4",
            Button.quiet("Use my location", cls := tw"min-h-11 font-semibold!", disabled <-- finding.signal,
              onClick --> Observer { _ => findStop() }),
            a(href := BusLocation.settings, cls := tw"text-sm", "Share with agents")),
          Text.hint(cls := tw"mb-3!", "Nearest stop lookup stays on this device. Tap ☆ to keep a favorite."))

      },
      Text.hint(role := "status", child.text <-- notice.signal),
      input(cls := "stop-search", typ := "search", aria.label := "Search stops or landmarks",
        placeholder := "Search stops or landmarks", value <-- query.signal,
        onInput.mapToValue --> query.writer),
      child <-- groups.map { sections =>
        if (sections.forall(_._2.isEmpty)) p(role := "status", "No stops match. Try a stop, landmark or town.")
        else div(sections.filter(_._2.nonEmpty).map { case (name, stops) =>
          div(cls := "stop-group", h2(name),
            Card(cls := tw"p-0! overflow-hidden", stops.map { stop =>
              val unavailable = origin.signal.combineWith(now).map {
                case (Some(start), time) if start != stop => !reachable(start, stop, time)
                case _ => false
              }
              div(cls := tw"flex border-0 border-t border-(--line) first:border-t-0",
                button(cls := tw"flex min-h-16 min-w-0 flex-1 cursor-pointer flex-col items-start justify-center border-0 bg-transparent px-4 py-2 text-left text-inherit [font:inherit] disabled:cursor-default disabled:opacity-55",
                  idAttr := s"stop-btn-${stop.name.replace(" ", "-")}",
                  disabled <-- unavailable,
                  cls.toggle(tw"bg-(--accent-soft)!") <-- origin.signal.map(_.contains(stop)),
                  span(cls := "stop-name", cls := tw"font-semibold", stop.name),
                  Option.when(stop.altName.nonEmpty)(span(cls := "hint", stop.altName.stripPrefix("(").stripSuffix(")"))),
                  child <-- unavailable.map(u => if (u) span(cls := "hint", "No direct departure for this trip") else emptyNode),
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
                button(cls := "favorite-stop", cls := tw"w-12 flex-none cursor-pointer border-0 bg-transparent p-0 text-2xl text-(--accent)",
                  aria.label <-- favorites.signal.map(f => s"${if (f.contains(stop)) "Unfavorite" else "Favorite"} ${stop.name}"),
                  aria.pressed <-- favorites.signal.map(_.contains(stop).toString),
                  child.text <-- favorites.signal.map(f => if (f.contains(stop)) "★" else "☆"),
                  onClick --> Observer { _ =>
                    favorites.update(f => if (f.contains(stop)) f.filterNot(_ == stop) else f :+ stop)
                    db.saveStopPreferences("stops:favorites", favorites.now())
                  }),
              )
            }))
        })
      },
    )
  }
}
