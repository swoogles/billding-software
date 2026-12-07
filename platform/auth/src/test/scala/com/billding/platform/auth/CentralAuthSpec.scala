package com.billding.platform.auth

import com.billding.platform.hosting.*
import zio.*
import zio.http.*
import zio.test.*

/** Central sign-in end to end, in process: a fake browser follows redirects across the auth
  * server and two members-only apps, keeping a cookie jar per host as a real browser does.
  */
object CentralAuthSpec extends ZIOSpecDefault:

  private val host = HostConfig(port = 8080, baseDomain = "localhost")

  /** A members-only app that says who it sees. */
  private def echoApp(appName: String, sub: String, groups: Set[String]): HostedApp =
    new HostedApp:
      val name      = appName
      val subdomain = sub
      val access    = Access.Members(groups)
      def routes(context: AppContext) =
        ZIO.succeed(Routes(
          Method.GET / ""        -> handler((r: Request) => Response.text(s"$appName sees ${SignedInUser.email(r).getOrElse("nobody")}")),
          Method.POST / "change" -> handler((r: Request) => Response.text("changed")),
        ))

  private val publicApp: HostedApp = new HostedApp:
    val name      = "open"
    val subdomain = "open"
    val access    = Access.Public
    def routes(context: AppContext) =
      ZIO.succeed(Routes(Method.GET / "" -> handler((r: Request) => Response.text(s"open sees ${SignedInUser.email(r).getOrElse("nobody")}"))))

  private val family = echoApp("familyhello", "hello.family", Set("family"))
  private val club   = echoApp("club", "club", Set.empty)

  private val Family = "http://hello.family.localhost:8080"
  private val Club   = "http://club.localhost:8080"
  private val Open   = "http://open.localhost:8080"
  private val Auth   = "http://auth.localhost:8080"

  private val config = AuthConfig(
    signingKey = Array.fill(32)(7.toByte),
    admins     = Set("bill@example.com"),
    google     = None,
    github     = None,
    devLogin   = true,
  )

  /** The host with central sign-in, and its grants. */
  private def world(grants: Map[String, Set[String]]) =
    for
      store  <- GrantStore.inMemory(grants)
      client <- Client.default.build.map(_.get[Client])
      core   <- CentralAuth.make(host, config, store, client, List(family, club, publicApp))
      routes <- Host.build(host, List(AuthApp(core), family, club, publicApp), AuthGate(core))
    yield (routes, store)

  /** A browser: a cookie jar per host, and requests that carry the right cookies. */
  final class Browser(routes: Routes[Any, Response], jar: Ref[Map[String, Map[String, String]]]):
    def send(request: Request): ZIO[Scope, Nothing, Response] =
      val hostname = request.url.host.getOrElse("")
      for
        cookies  <- jar.get.map(_.getOrElse(hostname, Map.empty))
        withHost  = request.addHeader(Header.Host(hostname, request.url.port))
        withJar   = if cookies.isEmpty then withHost
                    else withHost.addHeader(Header.Cookie(NonEmptyChunk.fromIterable(
                      Cookie.Request(cookies.head._1, cookies.head._2),
                      cookies.tail.map((n, v) => Cookie.Request(n, v)),
                    )))
        response <- routes.runZIO(withJar)
        _        <- jar.update { all =>
                      val updated = response.headers.getAll(Header.SetCookie).foldLeft(all.getOrElse(hostname, Map.empty)) { (cs, set) =>
                        val c = set.value
                        if c.maxAge.contains(Duration.Zero) || c.content.isEmpty then cs - c.name else cs.updated(c.name, c.content)
                      }
                      all.updated(hostname, updated)
                    }
      yield response

    def get(url: String): ZIO[Scope, Nothing, Response] = send(Request.get(URL.decode(url).toOption.get))

    /** Follows redirects, returning the last response and every URL visited. */
    def browse(url: String, seen: List[String] = Nil): ZIO[Scope, Nothing, (Response, List[String])] =
      get(url).flatMap { r =>
        location(r) match
          // A relative Location resolves against the page that sent it, as in a browser.
          case Some(next) if seen.size < 10 => browse(java.net.URI(url).resolve(next).toString, seen :+ url)
          case _                            => ZIO.succeed((r, seen :+ url))
      }

    def postForm(url: String, fields: (String, String)*): ZIO[Scope, Nothing, Response] =
      send(Request.post(URL.decode(url).toOption.get, Body.fromURLEncodedForm(Form(fields.map(FormField.simpleField(_, _))*))))

    def cookies(hostname: String): UIO[Map[String, String]] = jar.get.map(_.getOrElse(hostname, Map.empty))

    def setCookie(hostname: String, name: String, value: String): UIO[Unit] =
      jar.update(all => all.updated(hostname, all.getOrElse(hostname, Map.empty).updated(name, value)))

  private def browser(routes: Routes[Any, Response]) = Ref.make(Map.empty[String, Map[String, String]]).map(Browser(routes, _))

  private def location(r: Response): Option[String] =
    if r.status.isRedirection then r.headers.get("Location") else None

  private def text(r: Response) = r.body.asString.orDie

  private val PendingField = """name="pending" value="([^"]+)"""".r

  /** Opens an app, signs in on the auth server's dev form as `email`, and follows back. */
  private def signIn(b: Browser, appUrl: String, email: String) =
    for
      (loginPage, _) <- b.browse(s"$appUrl/")
      pending        <- text(loginPage).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
      afterLogin     <- b.postForm(s"$Auth/dev-login", "email" -> email, "pending" -> pending)
      (landed, _)    <- b.browse(location(afterLogin).get)
    yield landed

  def spec = suite("Central sign-in")(
    test("a family member signs in once and gets into the family app") {
      for
        (routes, _) <- world(Map("wife@example.com" -> Set("group:family")))
        b           <- browser(routes)
        page        <- signIn(b, Family, "Wife@Example.com")
        body        <- text(page)
      yield assertTrue(page.status == Status.Ok, body == "familyhello sees wife@example.com")
    },
    test("an OpenSpaces-only person is signed in but kept out of the family app") {
      for
        (routes, _) <- world(Map("attendee@example.com" -> Set("app:openspaces")))
        b           <- browser(routes)
        page        <- signIn(b, Family, "attendee@example.com")
        body        <- text(page)
      yield assertTrue(page.status == Status.Forbidden, body.contains("attendee@example.com"))
    },
    test("signed in once, another app needs no second sign-in, and still checks its own grants") {
      for
        (routes, _)   <- world(Map("wife@example.com" -> Set("group:family")))
        b             <- browser(routes)
        _             <- signIn(b, Family, "wife@example.com")
        (club, steps) <- b.browse(s"$Club/")
      yield assertTrue(
        club.status == Status.Forbidden,              // signed in, but no grant for the club
        !steps.exists(_.contains("dev-login")),      // no sign-in page on the way
        steps.exists(_.startsWith(s"$Auth/authorize")),
      )
    },
    test("an admin may use every app with no grants") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        family      <- signIn(b, Family, "bill@example.com")
        (club, _)   <- b.browse(s"$Club/")
        clubText    <- text(club)
      yield assertTrue(family.status == Status.Ok, clubText == "club sees bill@example.com")
    },
    test("revoking a grant takes effect on the next request") {
      for
        (routes, store) <- world(Map("wife@example.com" -> Set("group:family")))
        b               <- browser(routes)
        before          <- signIn(b, Family, "wife@example.com")
        _               <- store.remove("wife@example.com", "group:family")
        after           <- b.get(s"$Family/")
      yield assertTrue(before.status == Status.Ok, after.status == Status.Forbidden)
    },
    test("one app's session cookie means nothing to another app") {
      for
        (routes, _) <- world(Map("wife@example.com" -> Set("all")))
        b           <- browser(routes)
        _           <- signIn(b, Family, "wife@example.com")
        session     <- b.cookies("hello.family.localhost").map(_(AuthCore.SessionCookie))
        thief       <- browser(routes)
        _           <- thief.setCookie("club.localhost", AuthCore.SessionCookie, session)
        response    <- thief.get(s"$Club/")
      yield assertTrue(location(response).exists(_.startsWith(s"$Auth/authorize")))
    },
    test("a sign-in code works once") {
      for
        (routes, _)   <- world(Map("wife@example.com" -> Set("group:family")))
        b             <- browser(routes)
        (login, _)    <- b.browse(s"$Family/")
        pending       <- text(login).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
        afterLogin    <- b.postForm(s"$Auth/dev-login", "email" -> "wife@example.com", "pending" -> pending)
        callback       = location(afterLogin).get
        nonce         <- b.cookies("hello.family.localhost").map(_(AuthCore.StateCookie))
        first         <- b.get(callback)
        // Same browser, state cookie restored: only the code's one-time check can refuse it now.
        _             <- b.setCookie("hello.family.localhost", AuthCore.StateCookie, nonce)
        replay        <- b.get(callback)
        replayText    <- text(replay)
      yield assertTrue(first.status == Status.Found, replay.status == Status.BadRequest, replayText.contains("already used"))
    },
    test("the auth server only sends codes to a registered app's own callback") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        evil        <- b.get(s"$Auth/authorize?app=familyhello&redirect_uri=${Web.encode("http://evil.example/cb")}&state=s")
        unknown     <- b.get(s"$Auth/authorize?app=nope&redirect_uri=${Web.encode(s"$Family/auth/callback")}&state=s")
      yield assertTrue(evil.status == Status.BadRequest, unknown.status == Status.BadRequest)
    },
    test("a sign-in finished in another browser is refused (login CSRF)") {
      for
        (routes, _) <- world(Map("wife@example.com" -> Set("group:family")))
        attacker    <- browser(routes)
        (login, _)  <- attacker.browse(s"$Family/")
        pending     <- text(login).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
        victim      <- browser(routes)
        response    <- victim.postForm(s"$Auth/dev-login", "email" -> "attacker@example.com", "pending" -> pending)
      yield assertTrue(response.status == Status.BadRequest)
    },
    test("nobody can claim an identity with the header: it is stripped, everywhere") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        gated       <- b.send(Request.get(URL.decode(s"$Family/").toOption.get).addHeader(SignedInUser.HeaderName, "wife@example.com"))
        open        <- b.send(Request.get(URL.decode(s"$Open/").toOption.get).addHeader(SignedInUser.HeaderName, "wife@example.com"))
        openText    <- text(open)
      yield assertTrue(location(gated).exists(_.startsWith(s"$Auth/authorize")), openText == "open sees nobody")
    },
    test("a non-page request without a session gets 401, not a redirect") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        response    <- b.send(Request.post(URL.decode(s"$Family/change").toOption.get, Body.empty))
      yield assertTrue(response.status == Status.Unauthorized)
    },
    test("only admins see the grants page, and an admin can grant from it") {
      for
        (routes, store) <- world(Map("wife@example.com" -> Set("group:family")))
        wife            <- browser(routes)
        _               <- signIn(wife, Family, "wife@example.com")
        wifeAdmin       <- wife.get(s"$Auth/admin")
        bill            <- browser(routes)
        _               <- signIn(bill, Family, "bill@example.com")
        adminPage       <- bill.get(s"$Auth/admin").flatMap(text)
        csrf             = """name="csrf" value="([^"]+)"""".r.findFirstMatchIn(adminPage).map(_.group(1)).get
        added           <- bill.postForm(s"$Auth/admin/grants", "csrf" -> csrf, "action" -> "add", "email" -> "Kid@Example.com", "target" -> "group:family")
        forged          <- bill.postForm(s"$Auth/admin/grants", "csrf" -> "nope", "action" -> "add", "email" -> "x@example.com", "target" -> "all")
        targets         <- store.targetsFor("kid@example.com")
        forgedTargets   <- store.targetsFor("x@example.com")
      yield assertTrue(
        wifeAdmin.status == Status.Forbidden,
        location(added).contains("/admin"),
        targets == Set("group:family"),
        forged.status == Status.Ok, // the page again, with an error, and nothing saved
        forgedTargets.isEmpty,
      )
    },
    test("dev login can't be turned on outside localhost") {
      assertTrue(
        AuthConfig.fromEnv(Map("AUTH_SIGNING_KEY" -> java.util.Base64.getEncoder.encodeToString(Array.fill(32)(1.toByte)),
          "AUTH_DEV_LOGIN" -> "true"), hostIsLocal = false).left.exists(_.exists(_.contains("only allowed when BASE_DOMAIN is localhost")))
      )
    },
    test("settings problems are all reported at once, by name") {
      val problems = AuthConfig.fromEnv(Map("AUTH_GOOGLE_CLIENT_ID" -> "x"), hostIsLocal = true).left.toOption.get
      assertTrue(
        problems.exists(_.startsWith("AUTH_SIGNING_KEY is not set")),
        problems.exists(_.startsWith("AUTH_GOOGLE_CLIENT_ID is set but AUTH_GOOGLE_CLIENT_SECRET is not")),
      )
    },
  )
