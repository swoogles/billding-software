package com.billding.dance

import zio.http.*
import java.nio.charset.StandardCharsets.UTF_8
import java.util.UUID

/** A single public schedule entry. No dancer preferences are part of the file. */
object CalendarFile:
  val routes: Routes[Any, Response] = Routes(
    Method.GET / "calendar" / string("file") -> handler { (file: String, _: Request) =>
      Butte.events.find(e => file == s"${e.id}.ics") match
        case None => Response.status(Status.NotFound)
        case Some(e) => Response(
          headers = Headers(
            Header.Custom("Content-Type", "text/calendar; charset=utf-8"),
            Header.ContentDisposition.attachment(file),
          ),
          body = Body.fromString(render(CalendarEntry(e))),
        )
    }
  )

  private def escape(s: String): String =
    s.replace("\\", "\\\\").replace("\r", "").replace("\n", "\\n").replace(",", "\\,").replace(";", "\\;")

  // iCalendar lines are limited to 75 bytes, including the space on continuation lines.
  private def fold(line: String): String =
    val out = new StringBuilder
    var used = 0
    line.codePoints().forEach { point =>
      val char = Character.toString(point)
      val size = char.getBytes(UTF_8).length
      if used + size > 75 then
        out.append("\r\n ")
        used = 1
      out.append(char)
      used += size
    }
    out.toString

  def render(entry: CalendarEntry): String =
    val kind = if entry.event.allDay then ";VALUE=DATE" else ""
    val uid = UUID.nameUUIDFromBytes(s"move-the-butte/${Butte.opening.start.take(4)}/${entry.event.id}".getBytes(UTF_8))
    List(
      "BEGIN:VCALENDAR", "VERSION:2.0", "PRODID:-//Billding Software//Move the Butte//EN",
      "BEGIN:VEVENT",
      s"UID:$uid",
      s"DTSTAMP:${Butte.updated.replace("-", "")}T000000Z",
      s"DTSTART$kind:${entry.start}",
      s"DTEND$kind:${entry.end}",
      s"SUMMARY:${escape(entry.title)}",
      s"LOCATION:${escape(entry.location)}",
      s"DESCRIPTION:${escape(entry.notes)}",
      "END:VEVENT", "END:VCALENDAR",
    ).map(fold).mkString("", "\r\n", "\r\n")
