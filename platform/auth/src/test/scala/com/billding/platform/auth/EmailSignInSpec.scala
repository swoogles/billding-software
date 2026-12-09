package com.billding.platform.auth

import com.billding.platform.mail.{Mailer, SmtpSettings}

import com.billding.platform.hosting.*
import zio.*
import zio.http.*
import zio.test.*
import TestBrowser.*

/** Signing in with a link sent by email, end to end in process. */
object EmailSignInSpec extends ZIOSpecDefault:

  private val host = HostConfig(port = 8080, baseDomain = "localhost")

  private def echoApp(appName: String, sub: String, appAccess: Access): HostedApp =
    new HostedApp:
      val name      = appName
      val subdomain = sub
      val access    = appAccess
      def routes(context: AppContext) =
        ZIO.succeed(Routes(
          Method.GET / ""       -> handler((r: Request) => Response.text(s"$appName / sees ${SignedInUser.email(r).getOrElse("nobody")}")),
          Method.GET / "deep"   -> handler((r: Request) => Response.text(s"$appName /deep sees ${SignedInUser.email(r).getOrElse("nobody")}")),
        ))

  private val family     = echoApp("familyhello", "hello.family", Access.Members(Set("family")))
  private val conference = echoApp("conference", "conference", Access.SignedIn)

  /** A SignedIn app that vouches for whoever opens its live invite link, /invite/ok. */
  private val club = new HostedApp:
    val name      = "club"
    val subdomain = "club"
    val access    = Access.SignedIn
    override def welcomesByEmail(email: String, path: String) = ZIO.succeed(path == "/invite/ok")
    def routes(context: AppContext) =
      ZIO.succeed(Routes(Method.GET / trailing -> handler((r: Request) => Response.text(s"club sees ${SignedInUser.email(r).getOrElse("nobody")}"))))

  private val Club = "http://club.localhost:8080"

  private val Family     = "http://hello.family.localhost:8080"
  private val Conference = "http://conference.localhost:8080"
  private val Auth       = "http://auth.localhost:8080"

  private val config = AuthConfig(Array.fill(32)(7.toByte), Set("bill@example.com"), None, None, devLogin = false,
    smtp = Some(SmtpSettings("smtp.example.com", 465, "sender@example.com", "pw", "sender@example.com", "Test")))

  private def world(grants: Map[String, Set[String]], authConfig: AuthConfig = config, signedInBefore: List[String] = Nil) =
    for
      store   <- GrantStore.inMemory(grants)
      ids     <- IdentityStore.inMemory(signedInBefore.map(e => VerifiedIdentity(e, "google", e, None)))
      mailer  <- Mailer.recording
      client  <- Client.default.build.map(_.get[Client])
      core    <- CentralAuth.make(host, authConfig, store, ids, client, List(family, conference, club), Some(mailer))
      clients <- CentralAuth.clients(core, client)
      routes  <- Host.build(host, List(AuthApp(core, clients), family, conference, club), AuthGate(core))
    yield (routes, mailer)

  private val PendingField = """name="pending" value="([^"]+)"""".r
  private val LinkPattern  = """(http://auth\.localhost:8080/email/sign-in\?token=\S+)""".r
  private val TokenField   = """name="token" value="([^"]+)"""".r

  /** Opens a page of an app and asks for a sign-in link; returns the page that answered. */
  private def askForLink(b: Browser, url: String, email: String) =
    for
      (loginPage, _) <- b.browse(url)
      pending        <- text(loginPage).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
      answer         <- b.postForm(s"$Auth/email/send", "email" -> email, "pending" -> pending)
      body           <- text(answer)
    yield (answer, body)

  private def links(mailer: Mailer.Recording) =
    mailer.sent.get.map(_.flatMap((to, _, body) => LinkPattern.findFirstIn(body).map(to -> _)))

  /** Opens the emailed link and clicks its Sign in button; follows wherever that leads. */
  private def useLink(b: Browser, link: String) =
    for
      page    <- b.get(link)
      token   <- text(page).map(TokenField.findFirstMatchIn(_).map(_.group(1)))
      clicked <- b.postForm(s"$Auth/email/sign-in", "token" -> token.getOrElse(""))
      landed  <- location(clicked) match
                   case Some(next) => b.browse(java.net.URI(s"$Auth/").resolve(next).toString).map(_._1)
                   case None       => ZIO.succeed(clicked)
    yield (page, clicked, landed)

  def spec = suite("Email sign-in")(
    test("a family member signs in with an emailed link and lands where they were going") {
      for
        (routes, mailer)  <- world(Map("wife@example.com" -> Set("group:family")))
        b                 <- browser(routes)
        (answer, body)    <- askForLink(b, s"$Family/deep", "Wife@Example.com")
        sent              <- links(mailer)
        (_, _, landed)    <- useLink(b, sent.head._2)
        landedBody        <- text(landed)
        subject           <- mailer.sent.get.map(_.head._2)
      yield assertTrue(
        answer.status == Status.Ok,
        body.contains("Check your email"),
        sent.map(_._1) == List("wife@example.com"),
        subject == "Sign in to familyhello",
        landedBody == "familyhello /deep sees wife@example.com",
      )
    },
    test("a link opened on another device signs that device in, at the app's front page") {
      for
        (routes, mailer) <- world(Map("wife@example.com" -> Set("group:family")))
        laptop           <- browser(routes)
        phone            <- browser(routes)
        _                <- askForLink(laptop, s"$Family/deep", "wife@example.com")
        sent             <- links(mailer)
        (_, _, landed)   <- useLink(phone, sent.head._2)
        body             <- text(landed)
      yield assertTrue(body == "familyhello / sees wife@example.com")
    },
    test("opening the link alone (a mail scanner) signs no one in and doesn't use it up") {
      for
        (routes, mailer) <- world(Map("wife@example.com" -> Set("group:family")))
        b                <- browser(routes)
        scanner          <- browser(routes)
        _                <- askForLink(b, s"$Family/", "wife@example.com")
        link             <- links(mailer).map(_.head._2)
        scanned          <- scanner.get(link)
        scannedTwice     <- scanner.get(link)
        scannerCookies   <- scanner.cookies("auth.localhost")
        (_, _, landed)   <- useLink(b, link)
        body             <- text(landed)
      yield assertTrue(scanned.status == Status.Ok, scannedTwice.status == Status.Ok, scannerCookies.isEmpty,
        body == "familyhello / sees wife@example.com")
    },
    test("a link works once") {
      for
        (routes, mailer)  <- world(Map("wife@example.com" -> Set("group:family")))
        b                 <- browser(routes)
        other             <- browser(routes)
        _                 <- askForLink(b, s"$Family/", "wife@example.com")
        link              <- links(mailer).map(_.head._2)
        _                 <- useLink(b, link)
        (_, again, _)     <- useLink(other, link)
        otherCookies      <- other.cookies("auth.localhost")
      yield assertTrue(again.status == Status.BadRequest, !otherCookies.contains(AuthCore.CentralCookie))
    },
    test("a link expires after 15 minutes") {
      for
        (routes, mailer) <- world(Map("wife@example.com" -> Set("group:family")))
        b                <- browser(routes)
        _                <- askForLink(b, s"$Family/", "wife@example.com")
        link             <- links(mailer).map(_.head._2)
        _                <- TestClock.adjust(16.minutes)
        page             <- b.get(link)
        (_, clicked, _)  <- useLink(b, link)
      yield assertTrue(page.status == Status.BadRequest, clicked.status == Status.BadRequest)
    },
    test("someone without access gets the same answer, but no email") {
      for
        (routes, mailer) <- world(Map("attendee@example.com" -> Set("app:conference")))
        b                <- browser(routes)
        (answer, body)   <- askForLink(b, s"$Family/", "attendee@example.com")
        sent             <- mailer.sent.get
      yield assertTrue(answer.status == Status.Ok, body.contains("Check your email"), sent.isEmpty)
    },
    test("a stranger's address gets no email, even for an app open to everyone signed in, and the same answer") {
      for
        (routes, mailer) <- world(Map.empty)
        b                <- browser(routes)
        (answer, body)   <- askForLink(b, s"$Conference/", "stranger@example.com")
        sent             <- mailer.sent.get
      yield assertTrue(answer.status == Status.Ok, body.contains("Check your email"), sent.isEmpty)
    },
    test("someone who has signed in before gets a link for an app open to everyone signed in") {
      for
        (routes, mailer) <- world(Map.empty, signedInBefore = List("regular@example.com"))
        b                <- browser(routes)
        _                <- askForLink(b, s"$Conference/", "regular@example.com")
        link             <- links(mailer).map(_.head._2)
        (_, _, landed)   <- useLink(b, link)
        body             <- text(landed)
      yield assertTrue(body == "conference / sees regular@example.com")
    },
    test("an app can vouch for someone new: opening its live invite link gets them a link, elsewhere nothing") {
      for
        (routes, mailer) <- world(Map.empty)
        b                <- browser(routes)
        _                <- askForLink(b, s"$Club/elsewhere", "newcomer@example.com")
        none             <- mailer.sent.get
        _                <- askForLink(b, s"$Club/invite/ok", "newcomer@example.com")
        link             <- links(mailer).map(_.head._2)
        (_, _, landed)   <- useLink(b, link)
        body             <- text(landed)
      yield assertTrue(none.isEmpty, body == "club sees newcomer@example.com")
    },
    test("repeated requests for one address send one email a minute") {
      for
        (routes, mailer) <- world(Map.empty, signedInBefore = List("regular@example.com"))
        b                <- browser(routes)
        _                <- askForLink(b, s"$Conference/", "regular@example.com")
        _                <- askForLink(b, s"$Conference/", "regular@example.com")
        afterTwo         <- mailer.sent.get.map(_.size)
        _                <- TestClock.adjust(61.seconds)
        _                <- askForLink(b, s"$Conference/", "regular@example.com")
        afterThree       <- mailer.sent.get.map(_.size)
      yield assertTrue(afterTwo == 1, afterThree == 2)
    },
    test("a link isn't sent to a browser that didn't start the sign-in") {
      for
        (routes, mailer) <- world(Map.empty)
        b                <- browser(routes)
        attacker         <- browser(routes)
        (loginPage, _)   <- b.browse(s"$Conference/")
        pending          <- text(loginPage).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
        answer           <- attacker.postForm(s"$Auth/email/send", "email" -> "x@example.com", "pending" -> pending)
        sent             <- mailer.sent.get
      yield assertTrue(answer.status == Status.BadRequest, sent.isEmpty)
    },
    test("without a mailer there's no email form, and sending is refused") {
      val noMail = config.copy(smtp = None, google = Some(OAuthClient("id", "secret")))
      for
        store   <- GrantStore.inMemory(Map.empty)
        ids     <- IdentityStore.inMemory()
        client  <- Client.default.build.map(_.get[Client])
        core    <- CentralAuth.make(host, noMail, store, ids, client, List(family))
        clients <- CentralAuth.clients(core, client)
        routes  <- Host.build(host, List(AuthApp(core, clients), family), AuthGate(core))
        b       <- browser(routes)
        (page, _) <- b.browse(s"$Family/")
        body    <- text(page)
        send    <- b.postForm(s"$Auth/email/send", "email" -> "x@example.com", "pending" -> "x")
      yield assertTrue(!body.contains("/email/send"), body.contains("Continue with Google"), send.status == Status.NotFound)
    },
    test("SMTP settings come from the environment, with Gmail's defaults") {
      val base = Map("AUTH_SIGNING_KEY" -> java.util.Base64.getEncoder.encodeToString(Array.fill(32)(1.toByte)))
      val ok   = AuthConfig.fromEnv(base ++ Map("AUTH_SMTP_USER" -> "me@example.com", "AUTH_SMTP_PASSWORD" -> "abcd efgh ijkl mnop"), hostIsLocal = false)
      val half = AuthConfig.fromEnv(base ++ Map("AUTH_SMTP_USER" -> "me@example.com"), hostIsLocal = false)
      val port = AuthConfig.fromEnv(base ++ Map("AUTH_SMTP_USER" -> "a", "AUTH_SMTP_PASSWORD" -> "b", "AUTH_SMTP_PORT" -> "x"), hostIsLocal = false)
      val smtp = ok.toOption.flatMap(_.smtp)
      assertTrue(
        smtp.map(_.host).contains("smtp.gmail.com"),
        smtp.map(_.port).contains(465),
        smtp.map(_.password).contains("abcdefghijklmnop"),
        smtp.map(_.from).contains("me@example.com"),
        half.left.toOption.exists(_.exists(_.contains("AUTH_SMTP_PASSWORD is not"))),
        port.left.toOption.exists(_.exists(_.contains("AUTH_SMTP_PORT"))),
      )
    },
  )
