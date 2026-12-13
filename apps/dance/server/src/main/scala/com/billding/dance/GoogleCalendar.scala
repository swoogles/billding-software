package com.billding.dance

import zio.*
import zio.json.*
import java.net.{URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{Duration as Timeout, OffsetDateTime}
import java.util.UUID

/** Only the publisher works with events. Dancers grant calendar-list access for one request. */
private[dance] object GoogleCalendar:
  val Subscribe = "https://www.googleapis.com/auth/calendar.calendarlist"
  val Publisher = "https://www.googleapis.com/auth/calendar.app.created"
  val Sharing   = "https://www.googleapis.com/auth/calendar.acls"
  val Base      = "https://www.googleapis.com/calendar/v3"
  val TokenUrl  = "https://oauth2.googleapis.com/token"
  def encode(s: String): String = URLEncoder.encode(s, UTF_8)
  def form(fields: (String, String)*): String = fields.map((k, v) => s"$k=${encode(v)}").mkString("&")

  final class Config(val clientId: String, val secret: String, val origin: String):
    val callback = origin + "/api/calendar/google/callback"

  // Avoid logging Google response bodies, consent codes or tokens, including on failed calls.
  final class Failed(val status: Int) extends Exception(s"Google Calendar request failed ($status)")
  final class Token(val access: String, val refresh: Option[String])
  private case class Credentials(access_token: String, refresh_token: Option[String], scope: String) derives JsonDecoder
  private case class Id(id: String) derives JsonDecoder
  private case class Entry(selected: Option[Boolean], hidden: Option[Boolean]) derives JsonDecoder
  private case class Acl(role: String) derives JsonDecoder

  trait Transport:
    def send(method: String, url: String, token: String, body: String): Task[(Int, String)]

  object Live extends Transport:
    private lazy val client = HttpClient.newBuilder().connectTimeout(Timeout.ofSeconds(8)).build()
    def send(method: String, url: String, token: String, body: String): Task[(Int, String)] =
      ZIO.attemptBlockingInterrupt {
        val request = HttpRequest.newBuilder(URI.create(url)).timeout(Timeout.ofSeconds(20))
        if token.nonEmpty then request.header("Authorization", "Bearer " + token)
        if body.nonEmpty then request.header("Content-Type", if url == TokenUrl then "application/x-www-form-urlencoded" else "application/json")
        val data = if body.isEmpty then HttpRequest.BodyPublishers.noBody() else HttpRequest.BodyPublishers.ofString(body)
        val res = client.send(request.method(method, data).build(), HttpResponse.BodyHandlers.ofString(UTF_8))
        res.statusCode() -> res.body()
      }.mapError(_ => Failed(0))

  private case class When(date: Option[String], dateTime: Option[String]) derives JsonEncoder
  private case class EventBody(summary: String, location: String, description: String, start: When, end: When,
    extendedProperties: Map[String, Map[String, String]]) derives JsonEncoder
  private case class Existing(id: String, extendedProperties: Map[String, Map[String, String]]) derives JsonDecoder
  private case class Page(items: List[Existing], nextPageToken: Option[String]) derives JsonDecoder

  private def eventBody(e: Event): EventBody =
    def at(time: String): When =
      if e.allDay then When(Some(time.take(10)), None)
      else When(None, Some(OffsetDateTime.parse(time).toInstant.toString))
    val entry = CalendarEntry(e)
    val base = EventBody(entry.title, entry.location, entry.notes, at(e.start), at(e.end), Map.empty)
    val hash = UUID.nameUUIDFromBytes(base.toJson.getBytes(UTF_8)).toString
    base.copy(extendedProperties = Map("private" -> Map("billdingDance" -> "1", "event" -> e.id, "version" -> hash)))

private[dance] final class GoogleCalendar(val config: GoogleCalendar.Config, http: GoogleCalendar.Transport):
  import GoogleCalendar.*

  private def parse[A: JsonDecoder](text: String): Task[A] =
    ZIO.fromEither(text.fromJson[A]).mapError(_ => Failed(502))

  private def request(method: String, url: String, token: String = "", body: String = ""): Task[String] =
    http.send(method, url, token, body).flatMap { (status, result) =>
      if status / 100 == 2 then ZIO.succeed(result) else ZIO.fail(Failed(status))
    }

  private def token(scope: String, fields: (String, String)*): Task[Token] =
    val data = form((List("client_id" -> config.clientId, "client_secret" -> config.secret) ++ fields)*)
    request("POST", TokenUrl, body = data).flatMap(parse[Credentials]).flatMap { c =>
      if !c.scope.split(" ").contains(scope) || c.access_token.isEmpty then ZIO.fail(Failed(403))
      else ZIO.succeed(Token(c.access_token, c.refresh_token))
    }

  def exchange(code: String, verifier: String, scope: String): Task[Token] =
    token(scope, "grant_type" -> "authorization_code", "redirect_uri" -> config.callback,
      "code" -> code, "code_verifier" -> verifier)

  def refresh(value: String): Task[String] =
    token(Publisher, "grant_type" -> "refresh_token", "refresh_token" -> value).map(_.access)

  /** Read only the chosen calendar's membership. A repeat tap can reveal a hidden subscription. */
  def subscribe(access: String, id: String): Task[Unit] =
    val list = Base + "/users/me/calendarList"
    val url = list + "/" + encode(id)
    def existing = request("GET", url, access).flatMap(parse[Entry]).flatMap { e =>
      if e.selected.contains(true) && !e.hidden.contains(true) then ZIO.unit
      else request("PATCH", url, access, """{"selected":true,"hidden":false}""").unit
    }
    existing.catchSome { case e: Failed if e.status == 404 =>
      request("POST", list, access, s"""{"id":${id.toJson},"selected":true}""").unit
        .catchSome { case conflict: Failed if conflict.status == 409 => existing }
    }

  def create(access: String, feed: CalendarFeed): Task[String] =
    val body = Map("summary" -> s"Move the Butte — ${feed.label}", "timeZone" -> "America/Denver")
    request("POST", Base + "/calendars", access, body.toJson).flatMap(parse[Id]).map(_.id)

  /** Only on explicit admin confirmation, for secondary calendars created by this app. */
  def publish(access: String, id: String): Task[Unit] =
    val acl = s"$Base/calendars/${encode(id)}/acl"
    val rule = """{"role":"reader","scope":{"type":"default"}}"""
    request("GET", acl + "/default", access).flatMap(parse[Acl]).flatMap { a =>
      if a.role == "reader" then ZIO.unit else ZIO.fail(Failed(409))
    }.catchSome { case e: Failed if e.status == 404 =>
      request("POST", acl + "?sendNotifications=false", access, rule).flatMap(parse[Acl]).flatMap { a =>
        ZIO.fail(Failed(403)).unless(a.role == "reader").unit
      }
    }

  /** Reconcile only tagged events. A list failure must never look like an empty calendar. */
  def sync(access: String, id: String, feed: CalendarFeed): Task[Unit] =
    val url = s"$Base/calendars/${encode(id)}/events"
    def read(page: Option[String]): Task[List[Existing]] =
      val query = "?privateExtendedProperty=billdingDance%3D1&maxResults=250" + page.fold("")(t => "&pageToken=" + encode(t))
      request("GET", url + query, access).flatMap(parse[Page]).flatMap { p =>
        p.nextPageToken.fold(ZIO.succeed(p.items))(next => read(Some(next)).map(p.items ++ _))
      }
    read(None).flatMap { current =>
      val managed = current.flatMap { item =>
        val props = item.extendedProperties.getOrElse("private", Map.empty)
        props.get("event").filter(_ => props.get("billdingDance").contains("1")).map(_ -> item)
      }.toMap
      val wanted = feed.events.map(e => e.id -> eventBody(e)).toMap
      ZIO.foreachDiscard(wanted) { (key, event) =>
        managed.get(key) match
          case None => request("POST", url, access, event.toJson).unit
          case Some(old) if old.extendedProperties == event.extendedProperties => ZIO.unit
          case Some(old) => request("PATCH", url + "/" + encode(old.id), access, event.toJson).unit
      } *> ZIO.foreachDiscard(managed -- wanted.keys) { (_, old) =>
        request("DELETE", url + "/" + encode(old.id), access).unit
      }
    }
