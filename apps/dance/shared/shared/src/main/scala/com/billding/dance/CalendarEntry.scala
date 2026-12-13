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
