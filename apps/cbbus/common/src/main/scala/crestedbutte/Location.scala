package crestedbutte

import zio.json._

enum Location(
  val name: String,
  val altName: String = "") {

  case FourWayUphill
      extends Location(
        "4-way",
        "(To Mountain)",
      )

  case MountaineerSquare
      extends Location(
        "Mountaineer Square",
        "(CBMR)",
      )

  case FourwayGunnison
      extends Location(
        "4-way",
        "(To Gunnison)",
      )

  // RTA stops
  case GunnisonCommunitySchools
      extends Location(
        "Community Schools",
        altName = "(Gunnison)",
      )

  case GunnisonLibrary
      extends Location(
        "Gunnison Library",
      )

  case EleventhAndVirginia extends Location("Eleventh & Virginia")

  case Safeway extends Location("Safeway", "(Pine & Highway 50)")

  case TellerAndHighwayFifty
      extends Location("Teller & Highway 50", "")

  case Western extends Location("Western", "Colorado & Ohio")

  case DenverAndHighwayOneThirtyFive
      extends Location("Denver & Highway 135", "(City Market)")

  case SpencerAndHighwayOneThirtyFive
      extends Location("Spencer & Highway 135", "(Walmart)")

  case TallTexan extends Location("Tall Texan", "(Flag Stop)")

  case OhioCreek extends Location("Ohio Creek", "(Flag Stop)")

  case Almont extends Location("Almont", "(Flag Stop)")

  case CBSouth extends Location("CB South", "(Red Mtn Park)")

  case Riverland extends Location("Riverland", "(Flag Stop)")

  case BrushCreek extends Location("Brush Creek", "(Flag Stop)")

  case Riverbend extends Location("Riverbend", "(Flag Stop)")

  case RecCenter extends Location("Rec Center")

  // Legacy map links have no direction. Directional lookups use RtaStops directly.
  def gpsCoordinates: Option[GpsCoordinates] = Some(RtaStops.point(this, southbound = this == FourwayGunnison).gps)

  val elementName: String =
    name
      .map((letter: Char) =>
        if (letter.isLetter) letter.toString else "_",
      )
      .mkString

  def matches(
    other: Location,
  ): Boolean =
    this == other || ( // Treat all 3 Four-way stops as equivalent
      (this == FourWayUphill || this == FourwayGunnison) &&
        (other == FourWayUphill || other == FourwayGunnison)
    )

}

object Location {
  val locationsAndIdxs = Location.values.zipWithIndex
  def encodeLocation(
    location: Location,
  ): Int =
    locationsAndIdxs
      .find(_._1 == location)
      .getOrElse(throw new Exception("encodeLocationFailure"))
      ._2

  def decodeLocation(
    locationIdx: Int,
  ): Location =
    locationsAndIdxs
      .find(_._2 == locationIdx)
      .getOrElse(throw new Exception("decodeLocationFailure"))
      ._1

  implicit val codec: JsonCodec[Location] =
    JsonCodec.int.transform(Location.decodeLocation,
                            Location.encodeLocation,
    )

}
