package com.billding.platform.hosting

import zio.*

import java.io.InputStream
import java.net.http.{HttpClient, HttpRequest, HttpResponse, HttpTimeoutException}
import java.net.{InetAddress, URI}
import scala.jdk.OptionConverters.*

/** Fetching a link a person gave us. Only public websites: anything local or a bare IP address is
  * refused, and so is a name that resolves to a private address, at every redirect too, so the
  * server can't be pointed at its own network.
  */
object PublicWeb:
  /** What went wrong, for the app to put in its own words. */
  enum Problem:
    /** Not a web address at all. */
    case NotALink
    /** A link, but not http or https. */
    case NotWeb
    /** It points at a private or local address. */
    case NotPublic
    /** There's no such site. */
    case NoSuchSite(host: String)
    case TookTooLong(host: String)
    case Unreachable(host: String)
    case TooManyRedirects(host: String)
    case BrokenRedirect(host: String)

  /** An answer, from wherever the redirects led. Read it with `read`, or `close` it. */
  final case class Reply(uri: URI, response: HttpResponse[InputStream]):
    def status: Int                          = response.statusCode()
    def header(name: String): Option[String] = response.headers().firstValue(name).toScala
    def close: UIO[Unit]                     = ZIO.attemptBlocking(response.body().close()).ignore

    /** At most `max` bytes of it; ask for one more than you allow to tell when it's too big. */
    def read(max: Int): Task[Array[Byte]] = ZIO.attemptBlocking {
      val in = response.body()
      try in.readNBytes(max) finally in.close()
    }

  /** "example.com", without a www. */
  def host(uri: URI): String = uri.getHost.toLowerCase.stripPrefix("www.")

  private lazy val http = HttpClient.newBuilder()
    .followRedirects(HttpClient.Redirect.NEVER) // each hop is checked below
    .connectTimeout(java.time.Duration.ofSeconds(8))
    .build()

  def check(raw: String): IO[Problem, URI] =
    for
      uri  <- ZIO.attempt(URI(raw.trim)).orElseFail(Problem.NotALink).filterOrFail(_.getHost != null)(Problem.NotALink)
      _    <- ZIO.fail(Problem.NotWeb).unless(Set("http", "https")(Option(uri.getScheme).fold("")(_.toLowerCase)))
      name  = uri.getHost.toLowerCase.stripSuffix(".")
      local = name == "localhost" || List(".localhost", ".internal", ".local").exists(name.endsWith) || !name.contains('.') ||
                name.matches("""^[\d.]+$""") || name.startsWith("[") || name.contains(':')
      _    <- ZIO.fail(Problem.NotPublic).when(local)
      ips  <- ZIO.attemptBlocking(InetAddress.getAllByName(name).toList).orElseFail(Problem.NoSuchSite(name))
      _    <- ZIO.fail(Problem.NotPublic).when(ips.exists(isPrivate))
    yield uri

  private[hosting] def isPrivate(ip: InetAddress): Boolean =
    val b = ip.getAddress
    ip.isLoopbackAddress || ip.isSiteLocalAddress || ip.isLinkLocalAddress || ip.isAnyLocalAddress || ip.isMulticastAddress ||
    (b.length == 16 && (b(0) & 0xfe) == 0xfc) ||                      // IPv6 unique local, including Fly's private network
    (b.length == 4 && (b(0) & 0xff) == 100 && (b(1) & 0xc0) == 64) || // carrier-grade NAT
    (b.length == 4 && (b(0) & 0xff) == 0)

  /** Checks the link and fetches it, following up to `redirects` redirects one checked hop at a
    * time. With 0, a redirect comes back as the answer.
    */
  def get(link: String, headers: Map[String, String] = Map.empty, timeout: Duration = 12.seconds, redirects: Int = 5): IO[Problem, Reply] =
    def hop(link: String, left: Int): IO[Problem, Reply] =
      for
        uri   <- check(link)
        reply <- send(uri, headers, timeout)
        to     = reply.header("location").filter(_ => redirects > 0 && Set(301, 302, 303, 307, 308)(reply.status))
        end   <- to match
                   case None => ZIO.succeed(reply)
                   case Some(location) =>
                     reply.close *>
                       (if left == 0 then ZIO.fail(Problem.TooManyRedirects(host(uri)))
                        else ZIO.attempt(uri.resolve(location)).orElseFail(Problem.BrokenRedirect(host(uri))).flatMap(next => hop(next.toString, left - 1)))
      yield end
    hop(link, redirects)

  private def send(uri: URI, headers: Map[String, String], timeout: Duration): IO[Problem, Reply] =
    val late = Problem.TookTooLong(host(uri))
    ZIO.attemptBlockingInterrupt {
      val request = HttpRequest.newBuilder(uri).timeout(timeout)
      headers.foreach(request.header(_, _))
      Reply(uri, http.send(request.GET().build(), HttpResponse.BodyHandlers.ofInputStream()))
    }.mapError {
      case _: HttpTimeoutException => late
      case _                       => Problem.Unreachable(host(uri))
    }.timeoutFail(late)(timeout + 2.seconds)
