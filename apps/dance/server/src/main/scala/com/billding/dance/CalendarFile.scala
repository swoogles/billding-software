package com.billding.dance

import zio.http.*
import java.nio.charset.StandardCharsets.UTF_8
import java.util.UUID

/** One-time downloads and public subscription feeds use the same event identifiers. */
object CalendarFile:
  private val contentType = Header.Custom("Content-Type", "text/calendar; charset=utf-8")

  val routes: Routes[Any, Response] = Routes(
    Method.GET / "calendar" / "feeds" / string("file") -> handler { (file: String, _: Request) =>
      CalendarFeed.fromFile(file) match
        case None => Response.status(Status.NotFound)
        case Some(feed) => Response(
          headers = Headers(contentType, Header.Custom("Cache-Control", "no-cache")),
          body = Body.fromString(renderCalendar(feed.events.map(CalendarEntry.apply), Some(s"Move the Butte — ${feed.label}"))),
        )
    },
    Method.GET / "calendar" / string("file") -> handler { (file: String, _: Request) =>
      Butte.events.find(e => file == s"${e.id}.ics") match
        case None => Response.status(Status.NotFound)
        case Some(e) => Response(
          headers = Headers(contentType, Header.ContentDisposition.attachment(file)),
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

  def render(entry: CalendarEntry): String = renderCalendar(List(entry), None)

  private def renderCalendar(entries: List[CalendarEntry], name: Option[String]): String =
    val header = List("BEGIN:VCALENDAR", "VERSION:2.0", "PRODID:-//Billding Software//Move the Butte//EN")
    val title = name.toList.map(n => s"X-WR-CALNAME:${escape(n)}")
    (header ++ title ++ entries.flatMap(eventLines) :+ "END:VCALENDAR").map(fold).mkString("", "\r\n", "\r\n")

  private def eventLines(entry: CalendarEntry): List[String] =
    val kind = if entry.event.allDay then ";VALUE=DATE" else ""
    val uid = UUID.nameUUIDFromBytes(s"move-the-butte/${Butte.opening.start.take(4)}/${entry.event.id}".getBytes(UTF_8))
    val revision = Butte.updated.replace("-", "")
    List(
      "BEGIN:VEVENT",
      s"UID:$uid",
      s"DTSTAMP:${revision}T000000Z",
      s"SEQUENCE:$revision",
      s"DTSTART$kind:${entry.start}",
      s"DTEND$kind:${entry.end}",
      s"SUMMARY:${escape(entry.title)}",
      s"LOCATION:${escape(entry.location)}",
      s"DESCRIPTION:${escape(entry.notes)}",
      "END:VEVENT",
    )
