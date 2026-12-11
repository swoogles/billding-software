package com.billding.dance

import zio.json.*

/** What kind of date it is; showings and shows involve every piece, rehearsals one. */
enum Kind derives JsonCodec:
  case Rehearsal, Showing, Stage, Dress, Show

/** A piece someone can be in. */
final case class Piece(id: String, name: String, style: String, when: String) derives JsonCodec

/** A place, with a search link for maps rather than a typed-out address. */
final case class Place(name: String, town: String) derives JsonCodec:
  def mapUrl: String = "https://www.google.com/maps/search/?api=1&query=" + s"$name, $town".replace(" ", "+").replace(",", "%2C")

/** A date on the schedule. `start` and `end` are ISO times with the Mountain offset; an all-day
  * date has only its day settled (times to be announced). No pieces means everyone.
  */
final case class Event(
  id: String,
  title: String,
  kind: Kind,
  start: String,
  end: String,
  place: Place,
  pieces: Set[String] = Set.empty,
  mandatory: Boolean = false,
  allDay: Boolean = false,
  note: String = "",
) derives JsonCodec:
  def involves(chosen: Set[String]): Boolean = pieces.isEmpty || pieces.exists(chosen)

/** A teaching video from a piece's leader (YouTube id, optionally starting partway in). */
final case class Video(piece: String, title: String, youtube: String, startSeconds: Int = 0, note: String = "") derives JsonCodec

final case class Link(title: String, url: String, note: String = "", piece: Option[String] = None) derives JsonCodec

/** Something to buy, bring or do, for one piece or everyone. */
final case class Todo(id: String, text: String, piece: Option[String] = None) derives JsonCodec

/** A person's own to-do. */
final case class OwnTodo(id: String, text: String, done: Boolean = false) derives JsonCodec

/** What a person has picked: their pieces, the shared to-dos they've done, and their own. */
final case class Prefs(pieces: Set[String] = Set.empty, done: Set[String] = Set.empty, own: List[OwnTodo] = Nil, chosen: Boolean = false)
    derives JsonCodec

object Prefs:
  val MaxOwn  = 100
  val MaxText = 200

  /** Why these prefs can't be saved, if they can't. */
  def problems(p: Prefs): List[String] =
    val unknown = p.pieces -- Butte.pieces.map(_.id)
    List(
      Option.when(unknown.nonEmpty)(s"there's no piece called ${unknown.mkString(", ")}"),
      Option.when(p.own.size > MaxOwn)(s"at most $MaxOwn of your own to-dos"),
      Option.when(p.own.exists(_.text.trim.isEmpty))("a to-do needs some words"),
      Option.when(p.own.exists(_.text.length > MaxText))(s"a to-do is at most $MaxText characters"),
      Option.when(p.own.map(_.id).distinct.size != p.own.size)("two to-dos share an id"),
      Option.when(p.done.size > 500)("too many to-dos marked done"),
    ).flatten

/** Everything the page shows. Edit here and push: it's the one place the schedule lives.
  * Source: the Move the Butte schedule (https://www.movethebutte.com/schedule) and Bill's calendar.
  */
object Butte:
  /** When this content was last brought up to date (shown at the bottom of the page). */
  val updated = "2026-12-11"

  val Uprising = "uprising"
  val Disco    = "roller-disco"

  val pieces: List[Piece] = List(
    Piece(Uprising, "Uprising", "Theatrical Lyrical", "Sundays 5:30–6:45 PM"),
    Piece(Disco, "Roller Disco", "Roller Disco", "Fridays 5:15–6:30 PM"),
  )

  val Gunnison = Place("Gunnison Arts Center", "Gunnison, CO")
  val Center   = Place("Center for the Arts", "Crested Butte, CO")

  private val Schedule = "https://www.movethebutte.com/schedule"

  /** Mountain Standard Time runs through the show (daylight time starts March 14, 2027). */
  private def at(day: String, time: String) = s"${day}T$time:00-07:00"

  private def rehearsals(piece: String, label: String, from: String, to: String, days: List[String]) =
    days.map(d => Event(s"$piece-$d", s"$label rehearsal", Kind.Rehearsal, at(d, from), at(d, to), Gunnison, Set(piece)))

  val events: List[Event] = (
    rehearsals(Uprising, "Uprising", "17:30", "18:45",
      List("2026-12-13", "2026-12-20", "2026-12-27", "2027-01-10", "2027-01-17", "2027-01-24", "2027-02-07")) ++
    rehearsals(Disco, "Roller Disco", "17:15", "18:30",
      List("2026-12-18", "2026-12-25", "2027-01-01", "2027-01-08", "2027-01-15", "2027-01-22", "2027-01-29", "2027-02-05", "2027-02-12")) ++
    List(
      Event("first-showing", "First Showing", Kind.Showing, at("2027-01-03", "12:00"), at("2027-01-03", "15:00"), Center,
        note = "Half the choreography must be done."),
      Event("second-showing", "Second Showing", Kind.Showing, at("2027-01-31", "12:00"), at("2027-01-31", "16:00"), Center,
        note = "95% of the choreography must be done."),
      Event("stage-day", "Piece rehearsals on stage", Kind.Stage, at("2027-02-14", "00:00"), at("2027-02-15", "00:00"), Center,
        mandatory = true, allDay = true, note = "Each piece gets a 20–30 minute slot; times announced January 29."),
      Event("dress", "Dress rehearsal", Kind.Dress, at("2027-02-16", "16:00"), at("2027-02-16", "23:00"), Center,
        mandatory = true, note = "Call 4 PM; plan to stay until at least 11 PM."),
      Event("opening", "Opening night", Kind.Show, at("2027-02-18", "16:30"), at("2027-02-18", "16:45"), Center, mandatory = true),
      Event("show-2", "Show night", Kind.Show, at("2027-02-19", "16:30"), at("2027-02-19", "16:45"), Center, mandatory = true),
      Event("matinee", "Matinee", Kind.Show, at("2027-02-20", "14:30"), at("2027-02-20", "14:45"), Center, mandatory = true),
      Event("finale", "Finale", Kind.Show, at("2027-02-20", "18:30"), at("2027-02-20", "18:45"), Center, mandatory = true),
    )
  ).sortBy(_.start)

  val opening: Event = events.find(_.id == "opening").get

  val videos: List[Video] = Nil

  val links: List[Link] = List(
    Link("Move the Butte schedule", Schedule, "The official dates, straight from the organizers."),
  )

  val todos: List[Todo] = Nil

  def piece(id: String): Option[Piece] = pieces.find(_.id == id)
