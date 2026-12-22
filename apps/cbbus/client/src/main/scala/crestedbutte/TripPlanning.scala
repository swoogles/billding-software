package crestedbutte

import com.billding.time.WallTime

object TripPlanning {
  def departures(segment: RouteSegment): Seq[RouteSegment] =
    segment.routeWithTimes.legs.flatMap(_.segmentFrom(segment.start.l, segment.end.l))
      .sortBy(_.start.t.localTime.value)

  /** Reuse a trip today without changing its stops, direction, IDs or stopovers.
    * Never wrap to an earlier departure or return a partially updated plan.
    */
  def useNow(plan: Plan, now: WallTime): Either[String, Plan] = {
    plan.routeSegments.zipWithIndex.foldLeft[Either[String, Vector[RouteSegment]]](Right(Vector.empty)) {
      case (result, (segment, index)) => result.flatMap { updated =>
        val pause = if (index == 0) 0 else {
          val previous = plan.routeSegments(index - 1)
          val gap = segment.start.t.localTime.value - previous.end.t.localTime.value
          if (gap < 0) gap + 1440 else gap
        }
        val cutoff = updated.lastOption
          .map(_.end.t.localTime.value + pause)
          .getOrElse(now.localTime.value + 1)
        val next = departures(segment)
          .find(s => s.start.t.localTime.value >= cutoff &&
            s.end.t.localTime.value >= s.start.t.localTime.value)
        next.toRight(s"No departure left today from ${segment.start.l.name} that fits this trip. Your trip has not changed.")
          .map(s => updated :+ s.withId(segment.id))
      }
    }.map(segments => Plan(segments))
  }

  /** The first ride from `start` to `end` after the plan's last one arrives (after `now` for an
    * empty plan): the other way up the valley if there's one, since most next rides go back.
    */
  def next(start: Location, end: Location, plan: Plan, now: WallTime): Option[RouteSegment] = {
    val last = plan.l.lastOption
    val routes = List(RTA.Southbound.componentName -> RTA.Southbound.fullSchedule, RTA.Northbound.componentName -> RTA.Northbound.fullSchedule)
      .sortBy { case (name, _) => last.exists(_.route == name) }
    val cutoff = last.fold(now)(_.end.t)
    routes.flatMap { case (_, route) =>
      route.segment(start, end).toList.flatten
        .filter(s => s.start.t.isAfter(cutoff) && !s.end.t.isBefore(s.start.t))
        .sortBy(_.start.t.localTime.value).headOption
    }.headOption
  }

  /** The ride with `id` moved `by` places, and every ride at its first departure after the one
    * before, so the trip can still be ridden. One with no such departure keeps its time.
    * The same plan if it can't move that way.
    */
  def move(plan: Plan, id: Long, by: Int, now: WallTime): Plan = {
    val rides = plan.routeSegments
    val at = rides.indexWhere(_.id == id)
    if (at < 0 || !rides.indices.contains(at + by)) plan
    else rides.patch(at, Nil, 1).patch(at + by, Seq(rides(at)), 0).foldLeft(Plan(Seq.empty)) { (done, ride) =>
      // Its id stays, so its row on the page does too.
      val timed = next(ride.start.l, ride.end.l, done, now).fold(ride)(_.withId(ride.id))
      done.copy(l = done.l :+ timed)
    }
  }
}
