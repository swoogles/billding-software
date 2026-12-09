package crestedbutte

import com.billding.time.*
import zio.json.JsonCodec

case class StopTimeInfo(
  time: WallTime,
  waitingDuration: MinuteDuration)

object RouteName {
  private lazy val indexedComponentNames: Seq[(RouteName, Int)] =
    Seq(
      RTA.Southbound.componentName,
      RTA.Northbound.componentName,
    ).zipWithIndex

  def encode(
    name: RouteName,
  ): Int = indexedComponentNames.find(_._1 == name).get._2

  def decode(
    idx: Int,
  ): RouteName = indexedComponentNames.find(_._2 == idx).get._1

  implicit lazy val codec: JsonCodec[RouteName] =
    JsonCodec.int.transform(decode, encode)
}

case class RouteName(
  userFriendlyName: String) {

  val name: String =
    userFriendlyName
      .map((letter: Char) =>
        if (letter.isLetter) letter.toString else "_",
      )
      .mkString

}

import zio.json._
implicit val wallTimeCodec: JsonCodec[WallTime] =
  JsonCodec.int.transform(WallTime.fromMinutes, _.localTime.value)

implicit val hourNotationCodec: JsonCodec[HourNotation] =
  DeriveJsonCodec.gen[HourNotation]

case class Plan(
  l: Seq[RouteSegment])
    derives JsonCodec:

  def withId(id: String): SavedPlan = SavedPlan(id, None, this)
  def withIdAndName(id: String, name: String): SavedPlan = SavedPlan(id, Some(name), this)

  val routeSegments: Seq[RouteSegment] = l

  val routePieces: Seq[RoutePiece] =
    if (routeSegments.isEmpty)
      routeSegments
    else
      routeSegments.tail.zipWithIndex
        .foldLeft[Seq[RoutePiece]](Seq(routeSegments.head)) {
          case (acc, (next, idx)) =>
            acc.last match
              case RouteSegment(r, s, e, _) =>
                (acc :+ RouteGap(e.t,
                                 next.start.t,
                                 idx * 1000L,
                )) :+ next
              case _ =>
                ??? // Eh, annoying, but not nearly as bad as the previous muck
        }

  val plainTextRepresentation: String =
    l.zipWithIndex
      .map(
        (
          leg,
          idx,
        ) => s"${leg.plainTextRepresentation}",
      )
      .mkString("\n\n") + "\n"

/** A saved plan with a stable UUID and an optional user-defined name.
  * The UUID is used as the storage key, so renaming doesn't create duplicates.
  */
case class SavedPlan(
  id: String,
  name: Option[String],
  plan: Plan)
    derives JsonCodec:
  
  def displayName: String = name.getOrElse("Untitled Trip")
  def withName(newName: String): SavedPlan = copy(name = Some(newName))
  def withPlan(newPlan: Plan): SavedPlan = copy(plan = newPlan)

object SavedPlan:
  import scala.scalajs.js
  import scala.scalajs.js.annotation.JSGlobal
  
  // Use browser's crypto.randomUUID() which is available in modern browsers
  @js.native
  @JSGlobal("crypto")
  private object Crypto extends js.Object:
    def randomUUID(): String = js.native
  
  private def generateId(): String = Crypto.randomUUID()
  
  def create(plan: Plan): SavedPlan = 
    SavedPlan(generateId(), None, plan)
  
  def create(plan: Plan, name: String): SavedPlan = 
    SavedPlan(generateId(), Some(name), plan)

object models {
  val allRoutes = List(
    RTA.Southbound.componentName,
    RTA.Northbound.componentName,
  )
}

case class RouteWithTimes(
  legs: Seq[RouteLeg]) {

  private def indexOfLegThatContains(
    other: RouteSegment,
  ) =
    val res = legs.indexWhere(leg =>
      leg.stops.exists(locationWithTime =>
        // TODO Make this more clear
        locationWithTime.t.localTime.value == other.start.t.localTime.value && locationWithTime.l == other.start.l,
      ),
    )
    Option.when(res != -1)(res)

  def nextAfter(
    original: RouteSegment,
  ): Option[RouteSegment] =
    for
      index <- indexOfLegThatContains(original)
      newIndex <-
        Option.when(index + 1 <= legs.size - 1)(
          index + 1,
        )
      newRoute <- legs(newIndex)
        .withSameStopsAs(original)
    yield RouteSegment.fromRouteLegWithId(newRoute, original.id)

  def allNextAfter(
    original: RouteSegment,
  ): Seq[RouteSegment] =
    nextAfter(original) match {
      case Some(next) =>
        allNextAfter(next) :+ next
      case None => Seq.empty
    }

  def nextBefore(
    original: RouteSegment,
  ): Option[RouteSegment] =
    for
      index <- indexOfLegThatContains(original)
      newIndex <-
        Option.when(index - 1 >= 0)(
          index - 1,
        )
      newRoute <- legs(newIndex)
        .withSameStopsAs(original)
      res = RouteSegment.fromRouteLegWithId(newRoute, original.id)
    yield res

  def allNextBefore(
    original: RouteSegment,
  ): Seq[RouteSegment] =
    nextBefore(original) match {
      case Some(next) =>
        next +: allNextBefore(next)
      case None => Seq.empty
    }

  def allRouteSegmentsWithSameStartAndStop(
    original: RouteSegment,
  ): Seq[RouteSegment] =
    allNextBefore(original).reverse ++ Seq(original) ++ allNextAfter(
      original,
    ).reverse

  val allStops: Seq[BusScheduleAtStop] =
    legs.foldLeft(Seq[BusScheduleAtStop]()) { case (acc, leg) =>
      leg.stops.foldLeft(acc) { case (innerAcc, stop) =>
        if (innerAcc.exists(_.location == stop.l))
          innerAcc.map {
            // TODO Confirm where we are getting routeName
            case BusScheduleAtStop(location, times, routeName)
                if location == stop.l =>
              BusScheduleAtStop(location,
                                times :+ stop.t,
                                leg.routeName,
              )
            case other => other
          }
        else
          innerAcc :+ BusScheduleAtStop(stop.l,
                                        Seq(stop.t),
                                        leg.routeName,
          )
      }
    }

}

object RouteWithTimes {
  def lookupRouteWithTimes(
    routeName: RouteName,
  ): RouteWithTimes = {

    import crestedbutte.RTA.{Northbound, Southbound}
    routeName match {
      case Southbound.componentName =>
        Southbound.fullSchedule.routeWithTimes
      case Northbound.componentName =>
        Northbound.fullSchedule.routeWithTimes
      case _ =>
        throw new IllegalArgumentException(
          s"Unknown route: $routeName",
        )
    }
  }

  def sched(
    routeName: RouteName,
    location: Location,
    routeConstructor: RouteLeg => RouteLeg,
    stopTimes: String*,
  ): RouteWithTimes = {
    val stopTimesTyped =
      stopTimes
        .flatMap(time =>
          RouteLeg(Seq(LocationWithTime(location, WallTime(time))),
                   routeName,
          ),
        )
    RouteWithTimes(
      stopTimesTyped
        .map(routeConstructor),
    )

  }

}

import MinuteDuration.* // TODO Just for the duration syntax
object RTA {
  object Northbound {
    val componentName = RouteName("Rta Northbound")

    def constructNormalRoute(
      routeLeg: RouteLeg,
    ): RouteLeg =
      routeLeg
        .plus(Location.GunnisonLibrary, 3.minutes)
        .plus(Location.GunnisonCommunitySchools, 1.minutes)
        .plus(Location.EleventhAndVirginia, 2.minutes)
        .plus(Location.Safeway, 2.minutes)
        .plus(Location.TellerAndHighwayFifty, 3.minutes)
        .plus(Location.Western, 2.minutes)
        .plus(Location.DenverAndHighwayOneThirtyFive, 4.minutes)
        .plus(Location.SpencerAndHighwayOneThirtyFive, 2.minutes)
        .plus(Location.TallTexan, 2.minutes)
        .plus(Location.OhioCreek, 1.minutes)
        .plus(Location.Almont, 7.minutes)
        .plus(Location.CBSouth, 16.minutes)
        .plus(Location.Riverland, 6.minutes)
        .plus(Location.BrushCreek, 1.minutes)
        .plus(Location.Riverbend, 1.minutes)
        .plus(Location.FourWayUphill, 5.minutes)
        .plus(Location.MountaineerSquare, 8.minutes)

    // Winter 2026-27 schedule
    val normalRouteWithTimes =
      RouteWithTimes.sched(
        Northbound.componentName,
        Location.RecCenter,
        constructNormalRoute,
        "5:21 AM",
        "5:51 AM",
        "6:21 AM",
        "6:36 AM",
        "6:51 AM",
        "7:06 AM",
        "7:26 AM",
        "7:56 AM",
        "8:26 AM",
        "8:41 AM",
        "8:56 AM",
        "9:11 AM",
        "9:31 AM",
        "10:01 AM",
        "10:31 AM",
        "11:01 AM",
        "11:36 AM",
        "12:06 PM",
        "12:36 PM",
        "12:51 PM",
        "1:21 PM",
        "1:41 PM",
        "2:11 PM",
        "2:26 PM",
        "2:56 PM",
        "3:11 PM",
        "3:26 PM",
        "3:46 PM",
        "4:16 PM",
        "4:31 PM",
        "5:01 PM",
        "5:31 PM",
        "6:01 PM",
        "6:36 PM",
        "7:06 PM",
        "7:36 PM",
        "8:06 PM",
        "8:41 PM",
        "9:11 PM",
        "9:41 PM",
        "10:11 PM",
      )

    val fullSchedule = NamedRoute(
      RouteName("Rta Northbound"),
      normalRouteWithTimes,
    )
  }

  object Southbound {
    val componentName = RouteName("Rta Southbound")

    // Trips that arrive in Gunnison after the last northbound departure.
    // These buses finish the night at Spencer & Hwy 135.
    // Must be defined before normalRouteWithTimes, which uses it.
    private val endOfNightDepartures: Set[WallTime] =
      Set("10:00 PM", "10:30 PM", "11:00 PM", "11:30 PM").map(WallTime(_))

    // Winter 2026-27 schedule
    val normalRouteWithTimes =
      RouteWithTimes.sched(
        Southbound.componentName,
        Location.MountaineerSquare,
        constructNormalRoute,
        "6:40 AM",
        "7:10 AM",
        "7:40 AM",
        "7:55 AM",
        "8:10 AM",
        "8:25 AM",
        "8:45 AM",
        "9:15 AM",
        "9:45 AM",
        "10:00 AM",
        "10:15 AM",
        "10:30 AM",
        "10:50 AM",
        "11:20 AM",
        "11:50 AM",
        "12:20 PM",
        "12:55 PM",
        "1:25 PM",
        "1:55 PM",
        "2:10 PM",
        "2:40 PM",
        "3:00 PM",
        "3:30 PM",
        "3:45 PM",
        "4:15 PM",
        "4:30 PM",
        "4:45 PM",
        "5:05 PM",
        "5:35 PM",
        "5:50 PM",
        "6:20 PM",
        "6:50 PM",
        "7:20 PM",
        "7:55 PM",
        "8:25 PM",
        "8:55 PM",
        "9:25 PM",
        "10:00 PM",
        "10:30 PM",
        "11:00 PM",
        "11:30 PM",
      )

    def constructNormalRoute(
      routeLeg: RouteLeg,
    ): RouteLeg = {
      // Southbound buses continue past the Rec Center through Gunnison
      // and into a northbound loop.
      val throughGunnison =
        routeLeg
          .plus(Location.FourwayGunnison, 8.minutes)
          .plus(Location.Riverbend, 2.minutes)
          .plus(Location.BrushCreek, 1.minutes)
          .plus(Location.Riverland, 1.minutes)
          .plus(Location.CBSouth, 8.minutes)
          .plus(Location.Almont, 14.minutes)
          .plus(Location.OhioCreek, 8.minutes)
          .plus(Location.TallTexan, 1.minutes)
          .plus(Location.RecCenter, 3.minutes)
          .plus(Location.GunnisonLibrary, 3.minutes)
          .plus(Location.GunnisonCommunitySchools, 1.minutes)
          .plus(Location.EleventhAndVirginia, 2.minutes)
          .plus(Location.Safeway, 2.minutes)
          .plus(Location.TellerAndHighwayFifty, 3.minutes)
          .plus(Location.Western, 2.minutes)
          .plus(Location.DenverAndHighwayOneThirtyFive, 3.minutes)

      if (endOfNightDepartures.contains(routeLeg.head.t))
        throughGunnison
          .plus(Location.SpencerAndHighwayOneThirtyFive, 2.minutes)
      else throughGunnison
    }

    val fullSchedule = NamedRoute(
      RouteName("Rta Southbound"),
      normalRouteWithTimes,
    )
  }

}

trait RoutePiece {
  val id: Long
}

val random = new java.util.Random()

case class RouteGap(
  start: WallTime,
  endTime: WallTime,
  id: Long)
    extends RoutePiece

// NOTE: `id` is ephemeral UI-only state (see RouteSegment.Wire), but it is
// still part of the auto-generated case-class equality. Two segments that are
// logically identical but carry different ids therefore compare unequal — which
// can produce a false "dirty" signal after an id is regenerated (e.g. decoding
// a plan whose id was absent on the wire). Callers that need content equality
// should compare on (route, start, end). See isDirty in laminar/Components.
case class RouteSegment private (
  r: RouteName,
  s: LocationWithTime,
  e: LocationWithTime,
  id: Long)
    extends RoutePiece {

  assert(
    s.l != e.l,
    "RouteSegment must start and stop at different locations",
  )

  // These let us use good names for logical operations, while keeping shortest names for serialization
  val route = r
  val start = s
  val end = e

  val routeWithTimes: RouteWithTimes =
    RouteWithTimes.lookupRouteWithTimes(r)

  lazy val plainTextRepresentation =
    s"""${start.t.toDumbAmericanString}  ${start.l.name}
       |${end.t.toDumbAmericanString}  ${end.l.name}""".stripMargin

      /** TODO This all feels awkward.
        *
        * @param lwt
        * @param previousStartTime
        *   this ensures we only update one entry
        * @param previousEndTime
        * @return
        */
  def updateTimeAtLocation(
    lwt: LocationWithTime,
    previousStartTime: WallTime,
    previousEndTime: WallTime,
  ): RouteSegment =
    lwt.l match
      case s.l if s.t == previousStartTime =>
        copy(s = s.copy(t = lwt.t), id = id)
      case e.l if e.t == previousEndTime =>
        copy(e = e.copy(t = lwt.t), id = id)
      case other => this

  /** Same leg (times and route) carrying a different stable id — used when
    * re-timing a reordered plan so the UI can reconcile existing elements
    * instead of rebuilding them. */
  def withId(newId: Long): RouteSegment = copy(id = newId)
}

object RouteSegment {
  /** Wire representation used for (de)serialization.
    *
    * `id` is ephemeral, UI-only state: a stable identity used to drive FLIP
    * reorder animations and reconcile existing DOM elements within a session.
    * It is NOT a meaningful part of a persisted/shared plan. Making it optional
    * on the wire means a plan JSON that omits `id` — anything saved or shared
    * before `id` existed, or produced by any other code path — still decodes
    * (a fresh id is generated) instead of failing the whole plan and dropping
    * the user to a blank schedule on reload. Plans that DO carry an `id`
    * continue to round-trip byte-for-byte.
    */
  private case class Wire(
    r: RouteName,
    s: LocationWithTime,
    e: LocationWithTime,
    id: Option[Long] = None)
      derives JsonCodec

  implicit val codec: JsonCodec[RouteSegment] =
    JsonCodec[Wire].transform(
      w => RouteSegment(w.r, w.s, w.e, w.id.getOrElse(random.nextLong())),
      rs => Wire(rs.r, rs.s, rs.e, Some(rs.id)),
    )

  def attempt(
    r: RouteName,
    s: LocationWithTime,
    e: LocationWithTime,
  ) =
    for {
      firstPass <- Either.cond(
        s.l != e.l,
        RouteSegment(r, s, e, random.nextLong()),
        "Either: RouteSegment must start and stop at different locations",
      )

      secondPass <- Either.cond(
        WallTime.ordering.compare(s.t, e.t) <= 0,
        RouteSegment(r, s, e, random.nextLong()),
        "Either: RouteSegment must be in correct order. Start: " + s + "  End: " + e,
      )
    } yield secondPass

  def fromRouteLeg(
    routeLeg: RouteLeg,
  ): RouteSegment =
    RouteSegment(
      routeLeg.routeName,
      routeLeg.head,
      routeLeg.last,
      random.nextLong(),
    )

  def fromRouteLegWithId(
    routeLeg: RouteLeg,
    id: Long,
  ): RouteSegment =
    RouteSegment(
      routeLeg.routeName,
      routeLeg.head,
      routeLeg.last,
      id,
    )
}

object RouteLeg:
  def apply(
    stops: Seq[LocationWithTime],
    routeName: RouteName,
  ): Option[RouteLeg] =
    for
      head <- stops.headOption
      last <- stops.lastOption
    yield RouteLeg(stops, routeName, head, last)

// TODO Ensure no repeat Locations
case class RouteLeg private (
  stops: Seq[LocationWithTime],
  routeName: RouteName,
  head: LocationWithTime,
  last: LocationWithTime)
    derives JsonCodec {

  def segmentFrom(
    start: Location,
    destination: Location,
  ): Option[RouteSegment] =
    for
      startWithTime       <- stops.find(_.l.matches(start))
      destinationWithTime <- stops.find(_.l.matches(destination))
      res <- RouteSegment
        .attempt(routeName, startWithTime, destinationWithTime)
        .toOption
    yield res

  assert(stops.nonEmpty,
         "Empty Route",
  ) // TODO Upgrade into a true effect

  def withSameStopsAs(
    other: RouteSegment,
  ): Option[RouteLeg] =
    RouteLeg(
      stops.filter(stop =>
        // This List is a weird funky artifact from the switch to RouteSegment to RouteLeg
        List(other.start, other.end).exists(locationWithTime =>
          locationWithTime.l == stop.l,
        ),
      ),
      routeName,
    )

  // Assumes non-empty
  def plus(
    location: Location,
    busDuration: MinuteDuration,
  ): RouteLeg =
    copy(
      stops = stops :+ LocationWithTime(location,
                                        stops.last.t.plus(busDuration),
      ),
    )

  def ends =
    RouteLeg(
      Seq(
        stops.head,
        stops.last,
      ),
      routeName,
    )
}

case class NamedRoute(
  componentName: RouteName,
  routeWithTimes: RouteWithTimes) {

  val allStops: Seq[Location] =
    routeWithTimes.legs.head.stops.map(_.l)

  def segment(
    start: Location,
    end: Location,
  ): Option[Seq[RouteSegment]] =
    val result =
      routeWithTimes.legs
        .flatMap { leg =>
          leg.segmentFrom(start, end)
        }
        .filter(segment =>
          WallTime.ordering
            .compare(segment.start.t, segment.end.t) <= 0,
        )
    Option.when {
      result.nonEmpty
    } {
      result
    }
}

case class LocationWithTime(
  l: Location,
  t: WallTime)
    derives JsonCodec

case class BusScheduleAtStop(
  location: Location,
  times: Seq[WallTime],
  routeName: RouteName) {
  val locationsWithTimes =
    times.map(t => LocationWithTime(location, t))

}

object CompleteStopList {
  val values =
    Seq(
      Location.MountaineerSquare,
      Location.FourwayGunnison,
      Location.Riverbend,
      Location.BrushCreek,
      Location.Riverland,
      Location.CBSouth,
      Location.Almont,
      Location.OhioCreek,
      Location.TallTexan,
      Location.RecCenter,
      Location.GunnisonLibrary,
      Location.GunnisonCommunitySchools,
      Location.EleventhAndVirginia,
      Location.Safeway,
      Location.TellerAndHighwayFifty,
      Location.Western,
      Location.DenverAndHighwayOneThirtyFive,
      Location.SpencerAndHighwayOneThirtyFive,
    )

}

enum ServiceWorkerAction derives JsonCodec:
  case StartNotifications(
    plan: Plan)
  case StopNotifications
  case UpdatePlan(
    plan: Plan)
  case TestNotify
