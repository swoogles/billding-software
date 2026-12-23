package com.billding.platform.auth

import com.billding.platform.hosting.*
import zio.*
import zio.http.*
import zio.test.*
import TestBrowser.*

/** Central sign-in end to end, in process: a fake browser follows redirects across the auth
  * server and two members-only apps, keeping a cookie jar per host as a real browser does.
  */
object CentralAuthSpec extends ZIOSpecDefault:

  private val host = HostConfig(port = 8080, baseDomain = "localhost")

  /** A members-only app that says who it sees. */
  private def echoApp(appName: String, sub: String, groups: Set[String], appAccess: Option[Access] = None, open: Set[String] = Set.empty,
    visitors: Boolean = false): HostedApp =
    new HostedApp:
      val name      = appName
      val subdomain = sub
      val access    = appAccess.getOrElse(Access.Members(groups))
      override val publicPaths = open
      override val openToVisitors = visitors
      def routes(context: AppContext) =
        ZIO.succeed(Routes(
          Method.GET / ""        -> handler((r: Request) => Response.text(
            s"$appName sees ${SignedInUser.email(r).getOrElse("nobody")}" + SignedInUser.githubLogin(r).fold("")(l => s" (github $l)") + SignedInUser.name(r).fold("")(n => s" named $n")
          )),
          Method.POST / "change" -> handler((r: Request) => Response.text("changed")),
          Method.GET / "view.js" -> handler((r: Request) => Response.text(s"view for ${SignedInUser.email(r).getOrElse("nobody")}")),
          Method.GET / "granted" -> handler((r: Request) => Response.text(SignedInUser.isGranted(r).toString)),
          // Asks about someone else: OpenSpaces' admin view does, for each approved person.
          Method.GET / "holds" -> handler((r: Request) =>
            context.hasGrant(r.queryParam("who").getOrElse("")).map(g => Response.text(g.toString))
          ),
          // Like OpenSpaces' pending screen: signed in, but waiting for the app's own approval.
          Method.GET / "waiting" -> handler((r: Request) => SignedInUser.askForAccess(Response.text("pending"))),
        ))

  private val publicApp: HostedApp = new HostedApp:
    val name      = "open"
    val subdomain = "open"
    val access    = Access.Public
    def routes(context: AppContext) =
      ZIO.succeed(Routes(Method.GET / "" -> handler((r: Request) => Response.text(s"open sees ${SignedInUser.email(r).getOrElse("nobody")}"))))

  /** An old address that only forwards elsewhere: served, but not an app to list. */
  private val forwarder: HostedApp = new HostedApp:
    val name      = "old-address"
    val subdomain = "old"
    val access    = Access.Public
    override val listed = false
    def routes(context: AppContext) =
      ZIO.succeed(Routes(Method.GET / "" -> handler((r: Request) => Response.redirect(URL.root))))

  private val family = echoApp("familyhello", "hello.family", Set("family"))
  private val club   = echoApp("club", "club", Set.empty, open = Set("/view.js"))
  private val signedIn = echoApp("conference", "conference", Set.empty, Some(Access.SignedIn))
  private val readable = echoApp("show", "show", Set.empty, Some(Access.SignedIn), visitors = true)

  private val Family = "http://hello.family.localhost:8080"
  private val Club   = "http://club.localhost:8080"
  private val Open   = "http://open.localhost:8080"
  private val Auth   = "http://auth.localhost:8080"
  private val Conference = "http://conference.localhost:8080"
  private val Show       = "http://show.localhost:8080"
  private val Home       = "http://localhost:8080"

  private val config = AuthConfig(
    signingKey = Array.fill(32)(7.toByte),
    admins     = Set("bill@example.com"),
    google     = None,
    github     = None,
    devLogin   = true,
  )

  /** The host with central sign-in, and its grants. */
  private def world(grants: Map[String, Set[String]], policies: Map[String, Policy] = Map.empty) =
    for
      store  <- GrantStore.inMemory(grants, policies)
      ids    <- IdentityStore.inMemory()
      client <- Client.default.build.map(_.get[Client])
      apps    = List(family, club, publicApp, signedIn, readable, forwarder)
      core   <- CentralAuth.make(host, config, store, ids, client, apps :+ Launcher.registration)
      clients <- CentralAuth.clients(core, client)
      routes <- Host.build(host, AuthApp(core, clients) :: Launcher(core, host, apps) :: apps, AuthGate(core))
    yield (routes, store)

  private val PendingField = """name="pending" value="([^"]+)"""".r

  /** Opens an app, signs in on the auth server's dev form as `email`, and follows back. */
  private def signIn(b: Browser, appUrl: String, email: String, github: Option[String] = None) =
    for
      (loginPage, _) <- b.browse(s"$appUrl/")
      pending        <- text(loginPage).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
      afterLogin     <- b.postForm(s"$Auth/dev-login", (List("email" -> email, "pending" -> pending) ++ github.map("github" -> _))*)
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
    test("an admin's policy replaces the app's own rule: other groups, nobody but those let in, or anyone") {
      val grants = Map("wife@example.com" -> Set("group:family"), "pal@example.com" -> Set("group:friends"), "one@example.com" -> Set("app:conference"))
      def status(policies: Map[String, Policy], url: String, email: String) =
        for
          (routes, _) <- world(grants, policies)
          b           <- browser(routes)
          page        <- signIn(b, url, email)
        yield page.status
      val friends = Map("familyhello" -> Policy(false, Set("friends")))
      val closed  = Map("conference" -> Policy(false, Set.empty))
      for
        pal     <- status(friends, Family, "pal@example.com")
        wife    <- status(friends, Family, "wife@example.com")
        admin   <- status(friends, Family, "bill@example.com")
        anybody <- status(Map("familyhello" -> Policy(true, Set.empty)), Family, "stranger@example.com")
        out     <- status(closed, Conference, "stranger@example.com")
        granted <- status(closed, Conference, "one@example.com")
      yield assertTrue(pal == Status.Ok, wife == Status.Forbidden, admin == Status.Ok, anybody == Status.Ok,
        out == Status.Forbidden, granted == Status.Ok)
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
        gated       <- b.send(Request.get(URL.decode(s"$Family/").toOption.get).addHeader("Sec-Fetch-Mode", "navigate").addHeader(SignedInUser.HeaderName, "wife@example.com"))
        open        <- b.send(Request.get(URL.decode(s"$Open/").toOption.get).addHeader(SignedInUser.HeaderName, "wife@example.com"))
        openText    <- text(open)
      yield assertTrue(location(gated).exists(_.startsWith(s"$Auth/authorize")), openText == "open sees nobody")
    },
    test("a page's own requests without a session get 401, not a redirect to sign-in") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        post        <- b.send(Request.post(URL.decode(s"$Family/change").toOption.get, Body.empty))
        fetch       <- b.fetch(s"$Family/")
        page        <- b.get(s"$Family/")
      yield assertTrue(
        post.status == Status.Unauthorized,
        fetch.status == Status.Unauthorized,
        location(page).exists(_.startsWith(s"$Auth/authorize")),
      )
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
    test("someone turned away shows up for the admin, who lets them in and out with taps alone") {
      val Csrf = """name="csrf" value="([^"]+)"""".r
      def csrf(page: String) = Csrf.findFirstMatchIn(page).map(_.group(1)).get
      for
        (routes, store) <- world(Map.empty)
        kid             <- browser(routes)
        refused         <- signIn(kid, Family, "kid@example.com")
        bill            <- browser(routes)
        _               <- signIn(bill, Family, "bill@example.com")
        home            <- bill.get(s"$Auth/admin").flatMap(text)
        personLink       = s"/admin/people/${AdminPages.personId("kid@example.com")}"
        // The one-tap button under "Asking to get in".
        letIn           <- bill.postForm(s"$Auth/admin/grants", "csrf" -> csrf(home), "action" -> "add", "email" -> "kid@example.com",
                             "target" -> "group:family", "back" -> "/admin")
        afterHome       <- bill.get(s"$Auth/admin").flatMap(text)
        kidPage         <- bill.get(s"$Auth$personLink").flatMap(text)
        kidIn           <- kid.get(s"$Family/").flatMap(text)
        // Its switch on the person page turns it off again.
        off             <- bill.postForm(s"$Auth/admin/grants", "csrf" -> csrf(kidPage), "action" -> "remove", "email" -> "kid@example.com",
                             "target" -> "group:family", "back" -> personLink)
        targets         <- store.targetsFor("kid@example.com")
        sneaky          <- bill.postForm(s"$Auth/admin/grants", "csrf" -> csrf(kidPage), "action" -> "add", "email" -> "kid@example.com",
                             "target" -> "all", "back" -> "https://evil.example/")
      yield assertTrue(
        refused.status == Status.Forbidden,
        home.contains("Asking to get in"),
        home.contains("kid@example.com"),
        home.contains("wants familyhello"),
        home.contains("Add to Family group"),
        home.contains(personLink),
        location(letIn).contains("/admin"),
        !afterHome.contains("Asking to get in"),
        kidPage.contains("Family group"),
        kidPage.contains(">On<"),
        kidIn == "familyhello sees kid@example.com",
        location(off).contains(personLink),
        targets.isEmpty,
        location(sneaky).contains("/admin"),
      )
    },
    test("a signed-in-only app's own pending screen puts the person under 'Asking to get in' until granted") {
      val Csrf = """name="csrf" value="([^"]+)"""".r
      for
        (routes, _) <- world(Map.empty)
        attendee    <- browser(routes)
        _           <- signIn(attendee, Conference, "attendee@example.com")
        waiting     <- attendee.get(s"$Conference/waiting")
        bill        <- browser(routes)
        _           <- signIn(bill, Conference, "bill@example.com")
        before      <- bill.get(s"$Auth/admin").flatMap(text)
        _           <- bill.postForm(s"$Auth/admin/grants", "csrf" -> Csrf.findFirstMatchIn(before).map(_.group(1)).get,
                         "action" -> "add", "email" -> "attendee@example.com", "target" -> "app:conference", "back" -> "/admin")
        after       <- bill.get(s"$Auth/admin").flatMap(text)
      yield assertTrue(
        waiting.headers.get(SignedInUser.AccessRequestHeader).isEmpty,
        before.contains("wants conference"),
        before.contains("Let into conference"),
        !after.contains("Asking to get in"),
      )
    },
    test("a signed-in-only app lets in anyone signed in, with no grant") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        page        <- signIn(b, Conference, "stranger@example.com")
        body        <- text(page)
      yield assertTrue(page.status == Status.Ok, body == "conference sees stranger@example.com")
    },
    test("apps see the GitHub login linked to someone, whichever way they signed in") {
      for
        (routes, _) <- world(Map.empty)
        github      <- browser(routes)
        first       <- signIn(github, Conference, "dev@example.com", github = Some("octodev")).flatMap(text)
        // Later, the same person signs in another way (same verified email): still linked.
        other       <- browser(routes)
        second      <- signIn(other, Conference, "dev@example.com").flatMap(text)
        unlinked    <- browser(routes)
        third       <- signIn(unlinked, Conference, "someone@example.com").flatMap(text)
      yield assertTrue(
        first == "conference sees dev@example.com (github octodev)",
        second == "conference sees dev@example.com (github octodev)",
        third == "conference sees someone@example.com",
      )
    },
    test("nobody can claim a GitHub login with the header either") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        _           <- signIn(b, Conference, "someone@example.com")
        page        <- b.send(Request.get(URL.decode(s"$Conference/").toOption.get).addHeader(SignedInUser.GitHubLoginHeader, "torvalds"))
        body        <- text(page)
      yield assertTrue(body == "conference sees someone@example.com")
    },
    test("nobody can claim a name with the header; the gate passes on the one sign-in recorded") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        _           <- signIn(b, Conference, "someone@example.com")
        page        <- b.send(Request.get(URL.decode(s"$Conference/").toOption.get).addHeader(SignedInUser.NameHeader, "Linus"))
        body        <- text(page)
        store       <- IdentityStore.inMemory(List(VerifiedIdentity("zoe@example.com", "github", "1", Some("zoe"), Some("Zoë Ångström"))))
        profile     <- store.loginAndName("Zoe@Example.com")
        claimed      = SignedInUser.claim(Request.get(URL.root), "zoe@example.com", profile._1, name = profile._2)
      yield assertTrue(
        body == "conference sees someone@example.com",
        profile == (Some("zoe"), Some("Zoë Ångström")),
        SignedInUser.name(claimed).contains("Zoë Ångström"),
      )
    },
    test("a SignedIn app learns who holds a grant for it, and nobody can claim one with the header") {
      def granted(b: Browser) =
        b.send(Request.get(URL.decode(s"$Conference/granted").toOption.get).addHeader(SignedInUser.GrantedHeader, "true")).flatMap(text)
      for
        (routes, _) <- world(Map("host@example.com" -> Set("app:conference")))
        holder      <- browser(routes)
        _           <- signIn(holder, Conference, "host@example.com")
        guest       <- browser(routes)
        _           <- signIn(guest, Conference, "guest@example.com")
        admin       <- browser(routes)
        _           <- signIn(admin, Conference, "bill@example.com")
        h           <- granted(holder)
        g           <- granted(guest)
        a           <- granted(admin)
      yield assertTrue(h == "true", g == "false", a == "true")
    },
    test("an app can ask whether anyone holds its grant, by email or by linked GitHub login") {
      def holds(b: Browser, who: String) =
        b.send(Request.get(URL.decode(s"$Conference/holds?who=$who").toOption.get)).flatMap(text)
      for
        (routes, _) <- world(Map("host@example.com" -> Set("app:conference")))
        host        <- browser(routes)
        _           <- signIn(host, Conference, "host@example.com", github = Some("hosty"))
        b           <- browser(routes)
        _           <- signIn(b, Conference, "guest@example.com")
        byEmail     <- holds(b, "host@example.com")
        byLogin     <- holds(b, "hosty")
        guest       <- holds(b, "guest@example.com")
        stranger    <- holds(b, "nobody-on-github")
        admin       <- holds(b, "bill@example.com")
      yield assertTrue(byEmail == "true", byLogin == "true", guest == "false", stranger == "false", admin == "true")
    },
    test("every app's /auth/admin leads to the central admin page") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        response    <- b.send(Request.get(URL.decode(s"$Conference/auth/admin").toOption.get))
      yield assertTrue(response.status == Status.SeeOther, location(response).contains(s"$Auth/admin"))
    },
    test("/auth/signin signs a page in again and returns to it, and only within the app") {
      for
        (routes, _)    <- world(Map("wife@example.com" -> Set("group:family")))
        b              <- browser(routes)
        (loginPage, _) <- b.browse(s"$Family/auth/signin?return=%2Fview.js")
        pending        <- text(loginPage).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
        afterLogin     <- b.postForm(s"$Auth/dev-login", "email" -> "wife@example.com", "pending" -> pending)
        (landed, _)    <- b.browse(location(afterLogin).get)
        body           <- text(landed)
        elsewhere      <- b.get(s"$Family/auth/signin?return=%2F%2Fevil.example")
      yield assertTrue(body == "view for wife@example.com", location(elsewhere).contains("/"))
    },
    test("every app's /auth/apps leads back to the launcher, signed in or not") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        fromFamily  <- b.send(Request.get(URL.decode(s"$Family/auth/apps").toOption.get))
        fromSigned  <- b.send(Request.get(URL.decode(s"$Conference/auth/apps").toOption.get))
        fromPublic  <- b.get(s"$Open/auth/apps")
      yield assertTrue(
        fromFamily.status == Status.SeeOther,
        location(fromFamily).contains(s"$Home/"),
        location(fromSigned).contains(s"$Home/"),
        fromPublic.status == Status.SeeOther,
        location(fromPublic).contains(s"$Home/"),
      )
    },
    test("a Gmail address is one person whatever its dots: granted one way, signed in another") {
      for
        (routes, _) <- world(Map("Hali.Frasure@gmail.com" -> Set("group:family")))
        b           <- browser(routes)
        page        <- signIn(b, Family, "halifrasure@googlemail.com")
        body        <- text(page)
        other       <- browser(routes)
        dotted      <- signIn(other, Family, "h.a.l.i.frasure@gmail.com").flatMap(text)
      yield assertTrue(
        page.status == Status.Ok,
        body == "familyhello sees halifrasure@gmail.com",
        dotted == "familyhello sees halifrasure@gmail.com",
        com.billding.platform.hosting.Emails.canonical(" Bill.F+santa@Example.com ") == "bill.f+santa@example.com",
      )
    },
    test("signing in at the auth server itself lands on the launcher, never a dead end") {
      for
        (routes, _)    <- world(Map.empty)
        b              <- browser(routes)
        (loginPage, steps) <- b.browse(s"$Auth/")
        pending        <- text(loginPage).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
        afterLogin     <- b.postForm(s"$Auth/dev-login", "email" -> "bill@example.com", "pending" -> pending)
        (landed, _)    <- b.browse(location(afterLogin).get)
        body           <- text(landed)
        again          <- b.get(s"$Auth/")
      yield assertTrue(
        steps.exists(_.startsWith(s"$Home/")),
        body.contains("Signed in as bill@example.com"),
        body.contains("Manage who can use what"),
        location(again).contains(s"$Home/"),
      )
    },
    test("signing out from location sharing lets another account return to that page") {
      val url = s"$Home/auth/location"
      for
        (routes, _) <- world(Map.empty)
        b <- browser(routes)
        _ <- signIn(b, Home, "first@example.com")
        page <- b.browse(url).flatMap(pair => text(pair._1))
        out <- b.browse(s"$Home/auth/logout?next=location").flatMap(pair => text(pair._1))
        login <- b.browse(url).flatMap(pair => text(pair._1))
        pending = PendingField.findFirstMatchIn(login).get.group(1)
        after <- b.postForm(s"$Auth/dev-login", "email" -> "second@example.com", "pending" -> pending)
        (landed, path) <- b.browse(location(after).get)
        body <- text(landed)
        unsafe <- b.get(s"$Auth/logout?app=launcher&next=https://evil.example").flatMap(text)
      yield assertTrue(page.contains("""href="/auth/logout?next=location">Sign out"""),
        out.contains(s"""href="$url">Sign in again"""), path.last == url,
        body.contains("second@example.com"), !body.contains("first@example.com"),
        unsafe.contains(s"""href="$Home/">Sign in again"""))
    },
    test("signing out of an app and in again returns to that app") {
      for
        (routes, _)    <- world(Map("wife@example.com" -> Set("group:family")))
        b              <- browser(routes)
        _              <- signIn(b, Family, "wife@example.com")
        (signedOut, _) <- b.browse(s"$Family/auth/logout")
        outBody        <- text(signedOut)
        // Nobody can steer "Sign in again" elsewhere: only registered apps count.
        unknown        <- b.get(s"$Auth/logout?app=evil").flatMap(text)
        back            = """href="([^"]+)">Sign in again""".r.findFirstMatchIn(outBody).map(_.group(1))
        page           <- signIn(b, back.get.stripSuffix("/"), "wife@example.com").flatMap(text)
      yield assertTrue(
        back.contains(s"$Family/"),
        unknown.contains(s"""href="$Home/">Sign in again"""),
        page == "familyhello sees wife@example.com",
      )
    },
    test("the privacy page that Google's consent screen links to is public") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        page        <- b.send(Request.get(URL.decode(s"$Auth/privacy").toOption.get))
        body        <- text(page)
      yield assertTrue(page.status == Status.Ok, body.contains("Nothing is sold"))
    },
    test("the launcher at the base domain lists only the apps each person may open") {
      def listed(email: String, routes: Routes[Any, Response]) =
        for
          b    <- browser(routes)
          page <- signIn(b, Home, email).flatMap(text)
        yield page
      for
        (routes, _) <- world(Map("wife@example.com" -> Set("group:family")))
        wife        <- listed("wife@example.com", routes)
        stranger    <- listed("someone@example.com", routes)
        bill        <- listed("bill@example.com", routes)
      yield assertTrue(
        wife.contains("http://hello.family.localhost:8080/"),
        wife.contains("http://conference.localhost:8080/"),
        !wife.contains("http://club.localhost:8080/"),
        !stranger.contains("hello.family"),
        stranger.contains("http://conference.localhost:8080/"),
        bill.contains("http://club.localhost:8080/"),
        bill.contains("http://open.localhost:8080/"),
        !bill.contains("http://old.localhost:8080/"),
        bill.contains("/admin"),
        !wife.contains("/admin"),
      )
    },
    test("the launcher can be added to a Home Screen") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        page        <- signIn(b, Home, "someone@example.com").flatMap(text)
        manifest    <- b.send(Request.get(URL.decode(s"$Home/manifest.webmanifest").toOption.get))
        worker      <- b.send(Request.get(URL.decode(s"$Home/sw.js").toOption.get))
        icon        <- b.send(Request.get(URL.decode(s"$Home/icons/apple-touch-180.png").toOption.get))
        manifestText <- text(manifest)
      yield assertTrue(
        page.contains("""rel="manifest""""),
        page.contains("serviceWorker.register"),
        manifest.status == Status.Ok,
        manifestText.contains("Billding Software"),
        worker.status == Status.Ok,
        icon.status == Status.Ok,
      )
    },
    test("an app open to visitors serves them as nobody, and knows them once they sign in") {
      for
        (routes, _)    <- world(Map.empty)
        b              <- browser(routes)
        visitor        <- b.send(Request.get(URL.decode(s"$Show/").toOption.get)
                            .addHeader(Header.Custom(SignedInUser.HeaderName, "bill@example.com")))
        visitorText    <- text(visitor)
        (loginPage, _) <- b.browse(s"$Show/auth/signin?return=%2F")
        pending        <- text(loginPage).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
        afterLogin     <- b.postForm(s"$Auth/dev-login", "email" -> "dancer@example.com", "pending" -> pending)
        (landed, _)    <- b.browse(location(afterLogin).get)
        landedText     <- text(landed)
      yield assertTrue(
        visitor.status == Status.Ok,
        visitorText == "show sees nobody", // a forged identity header is stripped
        landedText == "show sees dancer@example.com",
      )
    },
    test("an app's public paths load without sign-in, as nobody, and nothing else does") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        view        <- b.send(Request.get(URL.decode(s"$Club/view.js").toOption.get)
                         .addHeader(Header.Custom(SignedInUser.HeaderName, "bill@example.com")))
        viewText    <- text(view)
        page        <- b.send(Request.get(URL.decode(s"$Club/").toOption.get))
        other       <- b.send(Request.get(URL.decode(s"$Club/view.js.map").toOption.get))
      yield assertTrue(
        view.status == Status.Ok,
        viewText == "view for nobody", // a forged identity header is stripped
        page.status != Status.Ok,
        other.status != Status.Ok,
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
