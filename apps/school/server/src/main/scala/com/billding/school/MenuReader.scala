package com.billding.school

import com.anthropic.models.messages.{Base64PdfSource, ContentBlockParam, DocumentBlockParam}
import com.billding.platform.claude.{Claude, ClaudeError}
import zio.*
import zio.json.*
import zio.json.ast.Json

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.time.{DayOfWeek, LocalDate, YearMonth}
import java.util.Base64
import scala.util.Try

/** A month's menu, read: its days, the note that applies to every day, and anything odd. */
final case class ReadMenu(month: YearMonth, dailyNote: Option[String], days: List[LunchDay], warnings: List[String])

/** Fetches a lunch menu PDF from the district's file host and has Claude read the calendar. */
final class MenuReader(claude: Claude):
  import MenuReader.*

  def fetch(link: String): IO[ClaudeError, (String, Array[Byte])] =
    for
      uri   <- ZIO.fromEither(checkLink(link)).mapError(ClaudeError(400, _))
      res   <- ZIO.attemptBlockingInterrupt(
                 http.send(
                   HttpRequest.newBuilder(uri).timeout(java.time.Duration.ofSeconds(20)).header("User-Agent", "BilldingSoftware-School/1").GET().build(),
                   HttpResponse.BodyHandlers.ofInputStream(),
                 )
               ).mapError(_ => ClaudeError(502, "Could not download that menu. Check the link and try again."))
      bytes <- ZIO.attemptBlocking { val in = res.body(); try in.readNBytes(MaxPdfBytes + 1) finally in.close() }
                 .mapError(_ => ClaudeError(502, "The menu download was cut off. Try again."))
      _     <- ZIO.fail(ClaudeError(422, s"The school's site answered ${res.statusCode()} for that link. It may have changed; copy it again from the menu page."))
                 .unless(res.statusCode() == 200)
      _     <- ZIO.fail(ClaudeError(422, "That file is too big to be a lunch menu.")).when(bytes.length > MaxPdfBytes)
      _     <- ZIO.fail(ClaudeError(422, "That link isn't a PDF. Use the link to the CBCS menu itself.")).unless(bytes.startsWith("%PDF".getBytes))
    yield (uri.toString, bytes)

  def read(pdf: Array[Byte], by: String): IO[ClaudeError, ReadMenu] =
    val document = ContentBlockParam.ofDocument(
      DocumentBlockParam.builder().source(Base64PdfSource.builder().data(Base64.getEncoder.encodeToString(pdf)).build()).build()
    )
    claude.ask(List(document, Claude.text(Prompt)), "school-menu", s"lunch menu PDF (${pdf.length / 1024} KB)", by)
      .flatMap(reply => ZIO.fromEither(parse(reply)).mapError(problem => ClaudeError(502, s"$problem Try again, or check the PDF is a lunch menu.")))

object MenuReader:
  /** The district's menus page (behind a bot check, so people open it, not the server). */
  val MenuPage = "https://www.gunnisonschools.net/departments-services/nutrition-services/~resource-collection/186"

  private val MaxPdfBytes = 15 * 1024 * 1024

  private lazy val http = HttpClient.newBuilder()
    .followRedirects(HttpClient.Redirect.NEVER)
    .connectTimeout(java.time.Duration.ofSeconds(8))
    .build()

  /** Only the district's file host (Finalsite), over https: the server never fetches anywhere else. */
  def checkLink(raw: String): Either[String, URI] =
    Try(URI(raw.trim)).toOption.filter(u => u.getHost != null) match
      case None => Left("That doesn't look like a link. Copy the whole address of the menu PDF.")
      case Some(u) =>
        val host = u.getHost.toLowerCase
        if u.getScheme != "https" || !(host == "finalsite.net" || host.endsWith(".finalsite.net")) then
          Left("That isn't a link to the school's menu file. Open the menu page, then share or copy the CBCS menu's link.")
        else if !Option(u.getPath).exists(_.toLowerCase.endsWith(".pdf")) then Left("That link isn't a PDF. Use the link to the CBCS menu itself.")
        else Right(u)

  val Prompt: String = """This PDF is a school's lunch menu for one month, laid out as a calendar: one square per weekday, with the day of the month in the square's corner and that day's lunch inside it.

Reply with only a JSON code block, in exactly this shape:

{
  "month": "2026-12",
  "dailyNote": "Fruit, white milk and chocolate skim milk offered daily.",
  "days": [
    { "day": 1, "items": ["Chicken Enchilada Casserole", "Salad"], "vegetarian": false, "allergens": ["dairy", "wheat"] },
    { "day": 4, "items": ["Lasagna Rollups", "Salad", "Garlic Bread"], "vegetarian": true, "allergens": ["dairy", "egg", "soy", "wheat"] },
    { "day": 21, "noSchool": true }
  ]
}

Rules:
- "month" is the menu's month and year, as YYYY-MM, from its title.
- One entry in "days" for every square that has a day number, in order. "day" is the number in that square's corner: always take it from the same square as the food, never from a neighbor.
- "items" is each dish in the square, top to bottom, as written. A dish name too long for one line wraps onto the next: join those lines into one item ("Chicken Enchilada" then "Casserole" is "Chicken Enchilada Casserole"; "Creamy Chicken & Vegetable" then "Casserole" is one item).
- The allergen line at the bottom of a square (for example "V*dairy, egg, soy, wheat") is not a dish. "vegetarian" is true when it starts with V. "allergens" are the words after the *, in lowercase.
- A square that says there is no school (or is a holiday or break) is { "day": N, "noSchool": true }. Put any other words in that square, such as an early release or a special event, in "note".
- "dailyNote" is what the menu says applies every day, if anything. Leave out notices about applications, contacts and equal opportunity.
- Skip squares with no day number, pictures, and the legend."""

  private def str(j: Option[Json]): String = j match
    case Some(Json.Str(s)) => s.trim
    case _                 => ""

  private def strings(j: Option[Json]): List[String] = j match
    case Some(Json.Arr(items)) => items.toList.collect { case Json.Str(s) if s.trim.nonEmpty => s.trim }
    case _                     => Nil

  private def bool(j: Option[Json]) = j.contains(Json.Bool(true))

  /** Claude's reply, checked: every day is a real weekday of the stated month, each once. */
  def parse(reply: String): Either[String, ReadMenu] =
    val start = reply.indexOf('{')
    val end   = reply.lastIndexOf('}')
    val json  = Option.when(start >= 0 && end > start)(reply.substring(start, end + 1)).flatMap(_.fromJson[Json].toOption)
    json match
      case Some(Json.Obj(top)) =>
        val data = top.toMap
        Try(YearMonth.parse(str(data.get("month")))).toOption match
          case None => Left("Couldn't tell which month the menu is for.")
          case Some(month) =>
            val warnings = List.newBuilder[String]
            val days = (data.get("days") match
              case Some(Json.Arr(items)) => items.toList
              case _                     => Nil
            ).flatMap { raw =>
              val f = raw match
                case Json.Obj(fields) => fields.toMap
                case _                => Map.empty[String, Json]
              val n = f.get("day") match
                case Some(Json.Num(v)) => Some(v.intValue)
                case Some(Json.Str(s)) => s.trim.toIntOption
                case _                 => None
              n.flatMap(d => Try(month.atDay(d)).toOption) match
                case None =>
                  warnings += s"Skipped a square with day ${n.fold("?")(_.toString)}, which isn't in ${month}."
                  None
                case Some(date) if date.getDayOfWeek == DayOfWeek.SATURDAY || date.getDayOfWeek == DayOfWeek.SUNDAY =>
                  warnings += s"Skipped $date, a weekend."
                  None
                case Some(date) =>
                  val items    = strings(f.get("items"))
                  val noSchool = bool(f.get("noSchool")) || items.isEmpty
                  Some(LunchDay(
                    date = date.toString,
                    noSchool = noSchool,
                    items = if noSchool then Nil else items,
                    vegetarian = !noSchool && bool(f.get("vegetarian")),
                    allergens = if noSchool then Nil else strings(f.get("allergens")).map(_.toLowerCase).distinct,
                    note = Option(str(f.get("note"))).filter(_.nonEmpty),
                  ))
            }
            val byDate = days.groupBy(_.date)
            byDate.collect { case (d, twice) if twice.size > 1 => d }.toList.sorted.foreach(d => warnings += s"$d appeared twice; kept the first.")
            val unique = days.distinctBy(_.date).sortBy(_.date)
            val weekdays = (1 to month.lengthOfMonth).map(month.atDay).filterNot(d => d.getDayOfWeek == DayOfWeek.SATURDAY || d.getDayOfWeek == DayOfWeek.SUNDAY)
            val missing  = weekdays.map(_.toString).filterNot(byDate.contains)
            if missing.nonEmpty then warnings += s"Nothing was read for ${missing.mkString(", ")}."
            if unique.forall(_.noSchool) then Left("No lunches were found on that menu.")
            else Right(ReadMenu(month, Option(str(data.get("dailyNote"))).filter(_.nonEmpty), unique, warnings.result()))
      case _ => Left("Claude's reply wasn't a menu.")
