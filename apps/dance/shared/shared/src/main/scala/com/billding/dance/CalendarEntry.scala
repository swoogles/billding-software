package com.billding.dance

import java.time.OffsetDateTime

/** Both calendar formats use UTC for timed events and local dates for all-day entries. */
final case class CalendarEntry(event: Event):
  private def date(iso: String): String =
    if event.allDay then iso.take(10).replace("-", "")
    else OffsetDateTime.parse(iso).toInstant.toString.replace("-", "").replace(":", "")

  val start = date(event.start)
  val end = date(event.end)
  val title = if event.kind == Kind.Show then s"${event.title} call" else event.title
  val location = s"${event.place.name}, ${event.place.town}"
  val notes = List("Move the Butte", event.note).filter(_.nonEmpty).mkString("\n")

/** The URL identifies a set of pieces, never an individual dancer. */
final class CalendarFeed private (val ids: Set[String]):
  val file = ids.toList.sorted.mkString("_") + ".ics"
  val path = s"/calendar/feeds/$file"
  val label = Butte.pieces.filter(p => ids(p.id)).map(_.name).mkString(" + ")
  def events: List[Event] = Butte.events.filter(_.involves(ids))

object CalendarFeed:
  def forPieces(ids: Set[String]): Option[CalendarFeed] =
    Option.when(ids.nonEmpty && ids.forall(id => Butte.piece(id).nonEmpty))(new CalendarFeed(ids))

  def fromFile(file: String): Option[CalendarFeed] =
    forPieces(file.stripSuffix(".ics").split("_").toSet).filter(_.file == file)
