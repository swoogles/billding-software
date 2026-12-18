package com.billding.dance

import zio.*
import zio.json.*

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration as Timeout

/** A video's title and description, as YouTube has them. No API key: the title is YouTube's
  * oEmbed (it works for unlisted videos), the description is read off the watch page and is left
  * empty if that page changes shape.
  */
trait YouTubeLookup:
  /** None if YouTube says there's no such video it will share (private, deleted). */
  def details(youtube: String): Task[Option[YouTubeDetails]]

object YouTubeLookup:
  final class Unreachable(stage: String, status: Int)
      extends Exception(s"YouTube lookup failed at $stage (status $status)")

  private case class OEmbed(title: String) derives JsonDecoder

  private val ShortDescription = "\"shortDescription\":(\"(?:[^\"\\\\]|\\\\.)*\")".r

  /** The description in a watch page, if it has one where YouTube puts it today. */
  def description(page: String): String =
    ShortDescription.findFirstMatchIn(page).flatMap(_.group(1).fromJson[String].toOption).getOrElse("")

  object Live extends YouTubeLookup:
    private lazy val client = HttpClient.newBuilder()
      .connectTimeout(Timeout.ofSeconds(8)).followRedirects(HttpClient.Redirect.NORMAL).build()

    private def get(url: String): Task[(Int, String)] = ZIO.attemptBlockingInterrupt {
      val request = HttpRequest.newBuilder(URI.create(url)).timeout(Timeout.ofSeconds(10))
        .header("User-Agent", "Mozilla/5.0 (compatible; billding-dance)")
        .header("Accept-Language", "en").GET().build()
      val res = client.send(request, HttpResponse.BodyHandlers.ofString(UTF_8))
      res.statusCode() -> res.body()
    }

    def details(youtube: String): Task[Option[YouTubeDetails]] =
      val watch = s"https://www.youtube.com/watch?v=$youtube"
      get(s"https://www.youtube.com/oembed?format=json&url=${java.net.URLEncoder.encode(watch, UTF_8)}")
        .mapError(_ => Unreachable("oembed", 0))
        .flatMap {
          case (200, body)                                      =>
            ZIO.fromEither(body.fromJson[OEmbed]).mapBoth(_ => Unreachable("oembed-parse", 200), o => Some(o.title))
          case (status, _) if status == 401 || status == 403 || status == 404 => ZIO.none
          case (status, _)                                      => ZIO.fail(Unreachable("oembed", status))
        }
        .flatMap {
          case None        => ZIO.none
          case Some(title) =>
            // The description is a nice-to-have: a failed page read still adds the video.
            get(watch).map {
              case (200, page) => description(page)
              case _           => ""
            }.catchAll(e => ZIO.logWarning(s"dance-video-description: ${e.getMessage}").as(""))
              .map(d => Some(YouTubeDetails(title, d)))
        }
