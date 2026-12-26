package com.billding.dance

import com.billding.platform.text.*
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

/** A teaching video for a piece: a rehearsal recording a leader uploaded. The server lines its
  * sound up with the piece's song (AudioSync) and puts the clean song over it (`songOffset`: the
  * song's time at the video's start), in a 720p copy any phone plays. Each phone downloads that
  * once (`version` changes if it's ever remade) and keeps it. `note` says what went differently,
  * e.g. the song wasn't found and the video keeps its own sound.
  */
final case class Video(id: String, piece: String, title: String, version: String = "", size: Long = 0,
    songOffset: Option[Double] = None, processing: Boolean = false, note: String = "") derives JsonCodec

/** A leader is about to upload a recording of `size` bytes for `piece`. */
final case class UploadRequest(piece: String, size: Long) derives JsonCodec

/** Where to send it: `url` takes one PUT of the file, for the next hour. */
final case class UploadTicket(id: String, url: String) derives JsonCodec

/** Once it's uploaded: the video to make from it. */
final case class VideoUpload(id: String, piece: String, title: String) derives JsonCodec

/** What the edit form sends. */
final case class VideoEdit(piece: String, title: String) derives JsonCodec

/** Every video, in the leaders' order, and whether the person asking may add, edit, reorder and
  * remove them: `leads` are the pieces they may post for (all of them for admins and grant holders).
  */
final case class VideoList(videos: List[Video], canEdit: Boolean, recentIds: Set[String] = Set.empty, leads: Set[String] = Set.empty)
    derives JsonCodec

object Video:
  val MaxTitle = 200
  /** Phones record big files; the 720p copy dancers download is far smaller. */
  val MaxBytes = 2_000_000_000L

  def problems(piece: String, title: String): List[String] =
    List(
      Option.when(Butte.piece(piece).isEmpty)("pick a piece"),
      Option.when(title.trim.isEmpty)("give it a title"),
      Option.when(title.trim.length > MaxTitle)(s"a title is at most $MaxTitle characters"),
    ).flatten

  /** A starting title from the file's name: "walk-on_take2.MOV" → "walk on take2". */
  def titleFrom(fileName: String): String =
    val base = fileName.reverse.dropWhile(_ != '.').drop(1).reverse match
      case "" => fileName
      case b  => b
    base.replaceAll("[_-]+", " ").squished.take(MaxTitle)

  /** "24 MB", "1.3 GB". */
  def megabytes(size: Long): String =
    if size >= 1_000_000_000L then f"${size / 1e9}%.1f GB" else s"${math.max(1, math.round(size / 1e6))} MB"

  /** The video `id` trades places with to move one up (-1) or down (+1) among `showing`; None
    * at either end.
    */
  def neighbour(showing: List[String], id: String, by: Int): Option[String] =
    val i = showing.indexOf(id)
    Option.when(i >= 0 && showing.indices.contains(i + by))(showing(i + by))

final case class Link(title: String, url: String, note: String = "", piece: Option[String] = None) derives JsonCodec

/** Leaders post for a piece. Older posts may have no piece. */
final case class Todo(id: String, text: String, piece: Option[String] = None) derives JsonCodec

/** What the leaders' to-do form sends. */
final case class TodoForm(text: String, piece: Option[String] = None) derives JsonCodec

/** The leaders' to-dos, and whether the person asking may add, edit and remove them. */
final case class TodoList(todos: List[Todo], canEdit: Boolean, leads: Set[String] = Set.empty) derives JsonCodec

object Todo:
  /** The to-do this form describes (trimmed), or what's wrong with it. */
  def from(id: String, f: TodoForm): Either[List[String], Todo] =
    val text = f.text.trim
    List(
      Option.when(text.isEmpty)("a to-do needs some words"),
      Option.when(text.length > Prefs.MaxText)(s"a to-do is at most ${Prefs.MaxText} characters"),
      Option.when(f.piece.flatMap(Butte.piece).isEmpty)("choose a piece"),
    ).flatten match
      case Nil      => Right(Todo(id, text, f.piece))
      case problems => Left(problems)

/** A person's own to-do, for one of their pieces or none. */
final case class OwnTodo(id: String, text: String, done: Boolean = false, piece: Option[String] = None) derives JsonCodec

/** What a person has picked: their pieces, the shared to-dos they've done, and their own. */
final case class Prefs(pieces: Set[String] = Set.empty, done: Set[String] = Set.empty, own: List[OwnTodo] = Nil, chosen: Boolean = false)
    derives JsonCodec:
  /** Only picking pieces or explicitly skipping dismisses the prompt. Older saves may lack the flag. */
  def needsPiecePrompt: Boolean = !chosen && pieces.isEmpty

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
      Option.when(p.own.flatMap(_.piece).exists(Butte.piece(_).isEmpty))("a to-do names a piece that doesn't exist"),
      Option.when(p.done.size > 500)("too many to-dos marked done"),
    ).flatten

/** Everything this version's page shows. The Blood version owns the schedule now: its `dance/schedule.json`, published
  * with `billding schedule --apply`, is what's in the database and its calendars. This server no longer writes this one
  * there, so a date changed here changes only this page: change it in both until this version is retired.
  * Source: the Move the Butte schedule (https://www.movethebutte.com/schedule) and Bill's calendar.
  */
object Butte:
  /** When this content was last brought up to date (shown at the bottom of the page). */
  val updated = "2026-12-17"

  val Uprising = "uprising"
  val Disco    = "roller-disco"

  val pieces: List[Piece] = List(
    Piece(Uprising, "Uprising", "Theatrical Lyrical", "Sundays 5:30–6:45 PM"),
    Piece(Disco, "Roller Disco", "Roller Disco", "Fridays 5:00–6:15 PM"),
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
    rehearsals(Disco, "Roller Disco", "17:00", "18:15",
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

  val links: List[Link] = List(
    Link("Move the Butte schedule", Schedule, "The official dates, straight from the organizers."),
  )


  def piece(id: String): Option[Piece] = pieces.find(_.id == id)
