package com.billding.cbbus

import com.billding.platform.hosting.AppTool
import com.billding.platform.hosting.AppTool.Field
import crestedbutte.*
import java.time.{ZoneId, ZonedDateTime}
import zio.*
import zio.json.*

object CbBusTools:
  private def label(l: Location) = s"${l.name} ${l.altName}".trim
  private def normalize(s: String) =
    s.toLowerCase(java.util.Locale.ROOT).replace("four", "4").replaceAll("[^a-z0-9]", "")

  private val aliases = Map("library" -> "gunnisonlibrary", "gunnisoncountylibrary" -> "gunnisonlibrary",
    "gunnisonreccenter" -> "reccenter", "gunnisonriver" -> "talltexan", "mtcrestedbuttetransitcenter" -> "cbmr",
    "11thvirginia" -> "eleventhvirginia", "redmountainpark" -> "cbsouth")

  private def distance(gps: GpsCoordinates, point: RtaStops.Point): Double =
    GpsCalculations.distanceInKmBetweenEarthCoordinates(gps.latitude, gps.longitude,
      point.gps.latitude, point.gps.longitude)

  private def stop(raw: String): IO[String, (Location, Option[GpsCoordinates])] =
    raw.split(",", -1).toList.map(_.trim.toDoubleOption) match
      case List(Some(lat), Some(lon)) if math.abs(lat) <= 90 && math.abs(lon) <= 180 =>
        val gps = GpsCoordinates(lat, lon)
        ZIO.succeed((RtaStops.nearest(gps)._1, Some(gps)))
      case _ => named(raw).map(l => (l, None))

  private def named(raw: String): IO[String, Location] = ZIO.fromEither(find(raw))

  private def find(raw: String): Either[String, Location] =
    val key = aliases.getOrElse(normalize(raw), normalize(raw))
    val matches = Location.values.filter(l => List(l.name, label(l), l.altName).exists(s => normalize(s) == key))
    matches.toList match
      case List(one) if key.nonEmpty => Right(one)
      case _ if key == "4way" => Right(Location.FourWayUphill) // segmentFrom matches both directions
      case _ => Left("Choose a specific stop from the timetables or supply latitude,longitude.")

  /** Every stop's name as people pick it, e.g. for TRMNL's bus settings. */
  def stopNames: List[String] = Location.values.toList.map(label).distinct.sorted

  /** The next `count` direct trips from one stop to another after `now`, as minutes of the day
    * (departure, arrival) in Mountain time, soonest first; for TRMNL's bus screen.
    */
  def upcoming(from: String, to: String, now: ZonedDateTime, count: Int): Either[String, Upcoming] =
    for
      f <- find(from)
      t <- find(to)
    yield
      val minutes = now.getHour * 60 + now.getMinute
      val trips = routes.flatMap(_.routeWithTimes.legs.flatMap(_.segmentFrom(f, t)))
        .map(s => (s.start.t.localTime.value, s.end.t.localTime.value, label(s.start.l), label(s.end.l)))
        .distinctBy(_._1)
        .sortBy(s => Math.floorMod(s._1 - minutes, 1440))
        .take(count)
      Upcoming(trips.headOption.fold(label(f))(_._3), trips.headOption.fold(label(t))(_._4),
        trips.map(s => Upcoming.Trip(s._1, s._2, Math.floorMod(s._1 - minutes, 1440))))

  final case class Upcoming(from: String, to: String, trips: List[Upcoming.Trip])
  object Upcoming:
    /** Minutes of the day, and how many minutes from now it leaves. */
    final case class Trip(departs: Int, arrives: Int, inMinutes: Int)

  private val routes = List(RTA.Northbound.fullSchedule, RTA.Southbound.fullSchedule)

  private[cbbus] def next(from: Location, to: Location, now: ZonedDateTime, base: String,
      origin: Option[GpsCoordinates] = None, destination: Option[GpsCoordinates] = None): Either[String, Map[String, String]] =
    val trips = routes.flatMap(_.routeWithTimes.legs.flatMap(_.segmentFrom(from, to)))
    val minutes = now.getHour * 60 + now.getMinute
    trips.minByOption(s => Math.floorMod(s.start.t.localTime.value - minutes - 1, 1440)) match
      case None => Left("No direct scheduled trip between those stops.")
      case Some(s) =>
        val start = s.start.t.localTime.value
        val end = s.end.t.localTime.value
        val date = if start <= minutes then now.toLocalDate.plusDays(1) else now.toLocalDate
        val arrival = if end < start then date.plusDays(1) else date
        val south = s.route == RTA.Southbound.componentName
        def proximity(prefix: String, l: Location, gps: Option[GpsCoordinates]) =
          val point = RtaStops.point(l, south)
          Map((prefix + "StopId") -> point.id) ++ gps.map(g =>
            (prefix + "StraightLineMeters") -> math.round(distance(g, point) * 1000).toString)
        Right((proximity("from", s.start.l, origin) ++ proximity("to", s.end.l, destination) ++ Map("from" -> label(s.start.l), "to" -> label(s.end.l),
          "departure" -> s"$date ${s.start.t}", "arrival" -> s"$arrival ${s.end.t}",
          "zone" -> "America/Denver", "plan" -> UrlEncoding.encode(Plan(List(s))),
          "planUrl" -> s"$base/?plan=${UrlEncoding.encode(Plan(List(s)))}&add=1")))

  val all = List(
    AppTool("next_bus", "Next direct scheduled bus in Mountain time. Use stop names or user-approved latitude,longitude. Nearest stops use straight-line distance. No walking time is included. Ask for a destination if missing. Hosts that render views show the trip as the app does, with other times and a save button: then answer in one short sentence and don't repeat the times. Otherwise show planUrl as a tappable link; opening it adds the trip to the device's plan.",
      List(Field("from", "Boarding stop from the timetable.", "Rec Center"),
        Field("to", "Destination stop from the timetable.", "Mountaineer Square")), view = Some("next-bus")) { (ctx, args) =>
      for
        from <- stop(args("from"))
        to <- stop(args("to"))
        now <- Clock.instant
        result <- ZIO.fromEither(next(from._1, to._1, now.atZone(ZoneId.of("America/Denver")), ctx.base, from._2, to._2))
      yield result
    },
  )
