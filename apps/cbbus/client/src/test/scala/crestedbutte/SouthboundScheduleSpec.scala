package crestedbutte

import com.billding.time.WallTime
import zio.test.*

object SouthboundScheduleSpec extends ZIOSpecDefault {
  private def legFrom(
    departure: String,
  ): RouteLeg =
    RTA.Southbound.fullSchedule.routeWithTimes.legs
      .find(_.head.t == WallTime(departure))
      .get

  private def timeAt(
    leg: RouteLeg,
    location: Location,
  ): WallTime =
    leg.stops.find(_.l == location).get.t

  def spec = suite("southbound schedule")(
    test("Rec Center arrival matches the printed schedule even without a matching northbound departure") {
      val leg = legFrom("10:00 AM")
      assertTrue(
        timeAt(leg, Location.TallTexan) == WallTime("10:43 AM"),
        timeAt(leg, Location.RecCenter) == WallTime("10:46 AM"),
        timeAt(leg, Location.GunnisonLibrary) == WallTime("10:49 AM"),
      )
    },
    test("daytime trips continue through Gunnison to Denver & Hwy 135") {
      val leg = legFrom("10:00 AM")
      assertTrue(leg.stops.last.l == Location.DenverAndHighwayOneThirtyFive)
    },
    test("the four late trips end the night at Spencer & Hwy 135") {
      val lateEnds =
        Seq("10:00 PM", "10:30 PM", "11:00 PM", "11:30 PM")
          .map(legFrom(_).stops.last.l)
      assertTrue(
        lateEnds.forall(_ == Location.SpencerAndHighwayOneThirtyFive),
        legFrom("9:25 PM").stops.last.l == Location.DenverAndHighwayOneThirtyFive,
      )
    },
    test("each direction has 41 trips") {
      assertTrue(
        RTA.Southbound.fullSchedule.routeWithTimes.legs.size == 41,
        RTA.Northbound.fullSchedule.routeWithTimes.legs.size == 41,
      )
    },
  )
}
