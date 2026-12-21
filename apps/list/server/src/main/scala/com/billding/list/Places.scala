package com.billding.list

/** Which saved store a phone is at, from one foreground location fix (Phase 2 #7). Pure, so the
  * rules are tested on their own: the server does the thinking, the page only sends the fix.
  */
object Places:
  /** A saved store's spot: where the phone was when someone said "I'm at this store". */
  final case class Spot(store: String, lat: Double, lng: Double, accuracy: Double)

  /** How far from a store's saved spot still counts as at it (a big car park, the far end). */
  val Radius = 300.0
  /** At most this much of each reading's stated accuracy widens the reach. */
  val MaxSlack = 200.0
  /** A fix vaguer than this (a cell-tower guess) says nothing about which store. */
  val MaxFixAccuracy = 1500.0
  /** Saving a store's spot needs a reading at least this close. */
  val MaxSaveAccuracy = 500.0

  private val EarthRadius = 6371008.8

  /** Great-circle distance in metres (haversine). */
  def metres(lat1: Double, lng1: Double, lat2: Double, lng2: Double): Double =
    val dLat = math.toRadians(lat2 - lat1)
    val dLng = math.toRadians(lng2 - lng1)
    val a    = math.pow(math.sin(dLat / 2), 2) + math.cos(math.toRadians(lat1)) * math.cos(math.toRadians(lat2)) * math.pow(math.sin(dLng / 2), 2)
    2 * EarthRadius * math.asin(math.min(1.0, math.sqrt(a)))

  /** Whether these are a place on Earth and a usable accuracy. */
  def valid(lat: Double, lng: Double, accuracy: Double): Boolean =
    !lat.isNaN && !lng.isNaN && !accuracy.isNaN && lat >= -90 && lat <= 90 && lng >= -180 && lng <= 180 && accuracy >= 0 && !accuracy.isInfinite

  /** The closest store whose spot is within reach of the fix, with how far it is: reach is
    * [[Radius]] widened by both readings' accuracy (each counted up to [[MaxSlack]]), so a rough
    * fix inside a store still finds it, while a vague one ([[MaxFixAccuracy]]) finds nothing.
    */
  def nearest(spots: List[Spot], lat: Double, lng: Double, accuracy: Double): Option[(Spot, Double)] =
    if !valid(lat, lng, accuracy) || accuracy > MaxFixAccuracy then None
    else
      spots
        .map(s => s -> metres(lat, lng, s.lat, s.lng))
        .filter((s, d) => d <= Radius + math.min(accuracy, MaxSlack) + math.min(s.accuracy, MaxSlack))
        .minByOption(_._2)
