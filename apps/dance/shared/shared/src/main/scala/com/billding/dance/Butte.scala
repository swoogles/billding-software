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

/** A teaching video for a piece (a YouTube id, optionally starting partway in), added on the page
  * by a leader pasting its link: the title and description come from YouTube. With `musicOffset`
  * (the song's time at the video's 0, AudioSync) it plays muted, with the piece's song from the
  * phone in step, so the video itself needn't carry the music.
  */
final case class Video(id: String, piece: String, title: String, youtube: String, startSeconds: Int = 0, description: String = "",
    musicOffset: Option[Double] = None) derives JsonCodec

/** What the add and edit forms send: the piece, the YouTube link as pasted, and where the song lines up. */
final case class VideoForm(piece: String, link: String, musicOffset: Option[Double] = None) derives JsonCodec

/** Every video, in the leaders' order, and whether the person asking may add, edit, reorder and
  * remove them: `leads` are the pieces they may post for (all of them for admins and grant holders).
  */
final case class VideoList(videos: List[Video], canEdit: Boolean, recentIds: Set[String] = Set.empty, leads: Set[String] = Set.empty)
    derives JsonCodec

/** What YouTube says about a video. */
final case class YouTubeDetails(title: String, description: String = "")

object Video:
  val MaxTitle       = 200
  val MaxDescription = 5000

  /** How far either way the song may be lined up, in seconds. */
  val MaxOffset = 3600.0

  /** The piece and YouTube id (with start) this form names, or what's wrong with it. */
  def check(f: VideoForm): Either[List[String], (String, Int)] =
    val link = YouTube.parse(f.link)
    List(
      Option.when(Butte.piece(f.piece).isEmpty)("pick a piece"),
      Option.when(link.isEmpty)("that doesn't look like a YouTube link"),
      Option.when(f.musicOffset.exists(o => o.isNaN || o.isInfinite || math.abs(o) > MaxOffset))("the song can't line up that far from the video"),
    ).flatten match
      case Nil      => Right(link.get)
      case problems => Left(problems)

  /** The video this form describes, titled and described as YouTube has it. */
  def from(id: String, f: VideoForm, details: YouTubeDetails): Either[List[String], Video] =
    check(f).map { (youtube, start) =>
      val title = details.title.trim.take(MaxTitle)
      Video(id, f.piece, if title.isEmpty then "Untitled video" else title, youtube, start, details.description.trim.take(MaxDescription),
        f.musicOffset.map(o => math.round(o * 1000) / 1000.0))
    }

  /** The video `id` trades places with to move one up (-1) or down (+1) among `showing`; None
    * at either end.
    */
  def neighbour(showing: List[String], id: String, by: Int): Option[String] =
    val i = showing.indexOf(id)
    Option.when(i >= 0 && showing.indices.contains(i + by))(showing(i + by))

/** YouTube links as people paste them: watch, youtu.be, shorts, live and embed links, with an
  * optional start time (t=90, t=1m30s, start=90), or a bare video id.
  */
object YouTube:
  private val Id      = "([A-Za-z0-9_-]{11})"
  private val Host    = """(?:https?://)?(?:(?:www|m|music)\.)?"""
  private val Forms   = List(
    raw"""${Host}youtu\.be/$Id.*""".r,
    raw"""${Host}youtube(?:-nocookie)?\.com/(?:shorts|live|embed|v)/$Id.*""".r,
    raw"""${Host}youtube\.com/watch\?(?:.*&)?v=$Id.*""".r,
    raw"""$Id""".r,
  )
  private val Time    = """.*[?&#](?:t|start)=(?:(\d+)h)?(?:(\d+)m)?(?:(\d+)s?)?(?:[&#].*)?""".r

  /** The video id and the second to start at. */
  def parse(link: String): Option[(String, Int)] =
    val l = link.trim
    Forms.iterator.map(_.unapplySeq(l)).collectFirst { case Some(List(id)) => id }.map { id =>
      val start = l match
        case Time(h, m, s) => List(h -> 3600, m -> 60, s -> 1).collect { case (n, k) if n != null => n.toInt * k }.sum
        case _             => 0
      (id, start)
    }

  /** A link back to it on YouTube, at its start time. */
  def watchUrl(v: Video): String =
    s"https://www.youtube.com/watch?v=${v.youtube}" + (if v.startSeconds > 0 then s"&t=${v.startSeconds}s" else "")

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

/** Everything the page shows. Edit here and push: it's the one place the schedule lives.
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
