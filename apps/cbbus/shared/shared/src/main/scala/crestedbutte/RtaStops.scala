package crestedbutte

/** Gunnison Valley RTA GTFS stops.txt, matched by trip sequence in stop_times.txt, Dec 2026.
  * https://mjcaction.com/MJC_GTFS_Public/gunnisonrta_google_transit.zip
  * TT is called Gunnison River in the feed and Tall Texan in the app.
  */
object RtaStops:
  final case class Point(id: String, gps: GpsCoordinates)

  def nearest(gps: GpsCoordinates): (Location, Double) =
    (for
      stop <- Location.values.toList
      south <- List(true, false)
      at = point(stop, south).gps
    yield stop -> GpsCalculations.distanceInKmBetweenEarthCoordinates(
      gps.latitude, gps.longitude, at.latitude, at.longitude)).minBy(_._2)

  def point(location: Location, southbound: Boolean): Point =
    import Location.*
    location match
      case GunnisonCommunitySchools => Point("GS", GpsCoordinates(38.550506, -106.936249))
      case EleventhAndVirginia => Point("11V", GpsCoordinates(38.545427, -106.935419))
      case Safeway => Point("S50", GpsCoordinates(38.544234, -106.929662))
      case TellerAndHighwayFifty => Point("C50", GpsCoordinates(38.54487, -106.92164))
      case Western => Point("CO", GpsCoordinates(38.547835, -106.922911))
      case DenverAndHighwayOneThirtyFive => Point("D135", GpsCoordinates(38.55189, -106.926714))
      case SpencerAndHighwayOneThirtyFive => Point("S135", GpsCoordinates(38.555567, -106.926677))
      case MountaineerSquare => Point("MCBTC", GpsCoordinates(38.900704, -106.966849))
      case FourwayGunnison => Point("CB4W", GpsCoordinates(38.869213, -106.981294))
      case RecCenter => Point("RC", GpsCoordinates(38.55536, -106.924614))
      case TallTexan =>
        if southbound then Point("TT_in", GpsCoordinates(38.579013, -106.922468))
        else Point("TT_out", GpsCoordinates(38.578748, -106.922119))
      case Almont =>
        if southbound then Point("almont_in", GpsCoordinates(38.665385, -106.846302))
        else Point("almont_out", GpsCoordinates(38.665671, -106.845829))
      case Riverland =>
        if southbound then Point("riverland_in", GpsCoordinates(38.847177, -106.946306))
        else Point("riverland_out", GpsCoordinates(38.847277, -106.946054))
      case BrushCreek =>
        if southbound then Point("brush_in", GpsCoordinates(38.850844, -106.951652))
        else Point("brush_out", GpsCoordinates(38.851057, -106.951454))
      case Riverbend =>
        if southbound then Point("riverbend_in", GpsCoordinates(38.854735, -106.959457))
        else Point("riverbend_out", GpsCoordinates(38.855133, -106.959622))
      case CBSouth => Point("cascadillia", GpsCoordinates(38.812548, -106.887951))
      case FourWayUphill => Point("CB4north", GpsCoordinates(38.870348, -106.980907))
      case OhioCreek =>
        if southbound then Point("OHCrk_in", GpsCoordinates(38.591506, -106.918066))
        else Point("OHCrk_out", GpsCoordinates(38.591333, -106.917784))
      case GunnisonLibrary => Point("GunnLib", GpsCoordinates(38.555314, -106.935922))
