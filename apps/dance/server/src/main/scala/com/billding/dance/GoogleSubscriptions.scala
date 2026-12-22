package com.billding.dance

import com.billding.platform.text.*
import com.billding.platform.hosting.{AppContext, SignedInUser}
import com.billding.platform.hosting.Requests.ok
import zio.*
import zio.http.*
import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import javax.sql.DataSource

private[dance] object GoogleSubscriptions:
  val Prefix = "/api/calendar/google"
  private val path = Method.GET / "api" / "calendar" / "google"
  private val disabled: Routes[Any, Response] = Routes(path -> handler(ok(Set.empty[String])))

  def start(context: AppContext, ds: DataSource): ZIO[Scope, Throwable, Routes[Any, Response]] =
    def setting(k: String) = context.env.get(k).flatMap(_.nonBlank)
    val config = for
      id <- setting("AUTH_GOOGLE_CLIENT_ID")
      secret <- setting("AUTH_GOOGLE_CLIENT_SECRET")
      key <- setting("AUTH_SIGNING_KEY")
    yield (GoogleCalendar.Config(id, secret, context.publicUrl), key)
    config match
      case None => ZIO.succeed(disabled)
      case Some((cfg, key)) =>
        for
          lock <- Semaphore.make(1)
          google = GoogleCalendar(cfg, GoogleCalendar.Live)
          publisher = GooglePublisher(ds, google, key, lock)
          // The host deploys a new schedule with the app. Retry later if Google is unavailable.
          _ <- publisher.sync.catchAll {
            case e: GoogleCalendar.Failed => ZIO.logWarning(s"Dance calendar sync failed (Google status ${e.status})")
            case _ => ZIO.logWarning("Dance calendar sync failed. Check the organizer connection.")
          }.repeat(Schedule.spaced(1.hour)).forkScoped
        yield GoogleSubscriptions(google, publisher).routes

/** Separate OAuth flow from Billding sign-in. No calendar permissions at login. */
private[dance] final class GoogleSubscriptions(google: GoogleCalendar, publisher: GooglePublisher):
  import GoogleSubscriptions.*
  import GoogleCalendar.*

  private val secure = google.config.origin.startsWith("https://")
  private val cookieName = if secure then "__Host-dance-calendar" else "dance-calendar"
  private val random = new SecureRandom()
  private val base64 = Base64.getUrlEncoder.withoutPadding()
  private def hash(s: String) = base64.encodeToString(MessageDigest.getInstance("SHA-256").digest(s.getBytes(UTF_8)))
  private def cookie(value: String): Cookie.Response =
    Cookie.Response(cookieName, value, path = Some(Path.root), maxAge = Some(if value.isEmpty then Duration.Zero else 10.minutes),
      isSecure = secure, isHttpOnly = true, sameSite = Some(Cookie.SameSite.Lax))

  private def page(title: String, body: String): Response =
    val html = s"""<!doctype html><html lang="en"><head><meta charset="utf-8">
      |<meta name="viewport" content="width=device-width, initial-scale=1">
      |<title>$title</title><link rel="stylesheet" href="/platform.css"><link rel="stylesheet" href="/app.css"></head>
      |<body><main><h1>$title</h1>$body<p><a href="/#schedule">Back to Schedule</a></p></main></body></html>""".stripMargin
    Response(body = Body.fromString(html)).addHeader(Header.Custom("Content-Type", "text/html; charset=utf-8"))
      .addHeader(Header.Custom("Content-Security-Policy", "frame-ancestors 'none'"))

  private def redirect(url: String) = Response(status = Status.SeeOther, headers = Headers(Header.Custom("Location", url)))
  private def protect(result: Task[Response]): UIO[Response] =
    result.catchAll { error =>
      val status = error match
        case e: Failed => e.status
        case _ => 0
      ZIO.logWarning(s"Dance calendar request failed (status $status)").as(
        page("Couldn’t connect to Google", "<p>Try again or use Copy calendar link on Schedule.</p>"))
    }.map(_.addHeader(Header.Custom("Cache-Control", "no-store")).addHeader(Header.Custom("Referrer-Policy", "strict-origin")))

  private def setup: Task[Response] = publisher.read.map { saved =>
    def button(action: String, label: String) =
      s"""<form method="post" action="$Prefix/$action"><button class="button" type="submit">$label</button></form>"""
    val ready = publisher.ready(saved)
    val live = publisher.published(saved).size
    val sharing = if ready then
      s"""<p>$live of 3 calendars published. The next step gives everyone read access to the three Dance calendars.
         |Use the same Google account. Google asks to manage sharing on calendars you own.
         |This step only shares the Dance calendars and does not store that permission.</p>
         |${if live < 3 then button("publish", "Publish Dance calendars") else ""}""".stripMargin
    else ""
    page("Google Calendar setup",
      s"""<p>Connect the organizer account to create and update calendars for Uprising, Roller Disco and both.
         |The server keeps an encrypted credential for these updates. Only the public schedule is copied.</p>
         |${button("connect", if ready then "Reconnect organizer" else "Connect organizer")}$sharing""".stripMargin)
  }

  private def permission(action: String, r: Request, saved: Map[String, String]): Option[String] =
    action match
      case "connect" if SignedInUser.isAdmin(r) => Some(Publisher)
      case "publish" if SignedInUser.isAdmin(r) && publisher.ready(saved) => Some(Sharing)
      case file if publisher.published(saved)(file) => Some(Subscribe)
      case _ => None

  private def start(action: String, r: Request): Task[Response] =
    if !r.headers.get("Origin").contains(google.config.origin) then ZIO.succeed(Response.status(Status.Forbidden))
    else publisher.read.map { saved =>
      permission(action, r, saved) match
        case None => Response.status(Status.Forbidden)
        case Some(scope) =>
          val verifier = base64.encodeToString(random.generateSeed(32))
          val state = action + ":" + hash(action + ":" + verifier)
          val query = form("client_id" -> google.config.clientId, "redirect_uri" -> google.config.callback,
            "response_type" -> "code", "state" -> state, "scope" -> scope,
            "code_challenge_method" -> "S256", "code_challenge" -> hash(verifier),
            "access_type" -> (if scope == Publisher then "offline" else "online"),
            "prompt" -> (if scope == Publisher then "consent select_account" else "select_account"))
          redirect("https://accounts.google.com/o/oauth2/v2/auth?" + query).addCookie(cookie(verifier))
    }

  private def callback(r: Request): Task[Response] =
    val verified = for
      verifier <- r.cookie(cookieName).map(_.content).filter(_.nonEmpty)
      state <- r.queryParam("state")
      action = state.takeWhile(_ != ':')
      if state == action + ":" + hash(action + ":" + verifier)
    yield (action, verifier)
    verified match
      case None => ZIO.succeed(page("Please try again", "<p>Open Schedule to start a new calendar request.</p>"))
      case Some((action, verifier)) =>
        publisher.read.flatMap { saved =>
          (permission(action, r, saved), r.queryParam("code").filter(_.nonEmpty)) match
            case (None, _) => ZIO.succeed(Response.status(Status.Forbidden))
            case (_, None) => ZIO.succeed(page("Google Calendar canceled", "<p>No changes made.</p>"))
            case (Some(scope), Some(code)) =>
              google.exchange(code, verifier, scope).flatMap { token =>
                scope match
                  case Publisher => publisher.connect(token).as(redirect(Prefix + "/setup"))
                  case Sharing => publisher.publish(token.access).as(redirect(Prefix + "/setup"))
                  case _ =>
                    val label = CalendarFeed.fromFile(action).get.label
                    google.subscribe(token.access, saved(action)).as(
                      page("You’re subscribed", s"<p>Move the Butte — $label is on your Google Calendar.</p>"))
              }
        }

  val routes: Routes[Any, Response] = Routes(
    path -> handler(publisher.read.map(s => ok(publisher.published(s))).orElseSucceed(ok(Set.empty[String]))),
    Method.GET / "api" / "calendar" / "google" / "setup" -> handler { (r: Request) =>
      if SignedInUser.isAdmin(r) then protect(setup) else ZIO.succeed(Response.status(Status.Forbidden))
    },
    Method.POST / "api" / "calendar" / "google" / string("action") -> handler { (action: String, r: Request) =>
      protect(start(action, r))
    },
    Method.GET / "api" / "calendar" / "google" / "callback" -> handler { (r: Request) =>
      protect(callback(r)).map(_.addCookie(cookie("")))
    },
  )
