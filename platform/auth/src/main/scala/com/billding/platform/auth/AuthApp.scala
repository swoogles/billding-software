package com.billding.platform.auth

import com.billding.platform.hosting.{Access, AppContext, HostedApp}
import zio.*
import zio.http.*

/** The auth server, at auth.<domain>. It proves who people are and hands members-only apps
  * one-time codes. It never decides access: each app's gate checks grants on every request.
  */
final class AuthApp(core: AuthCore, clients: ClientResolver) extends HostedApp:
  import AuthCore.*

  val name      = "auth"
  val subdomain = "auth"
  // Its own pages check the admin themselves; everyone must be able to reach the sign-in page.
  val access    = Access.Public

  private val mcp = McpAuthorization(core, clients, centralEmail, (resume, app) => loginPage(None, Some(resume), app.preferredLogin))

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    ZIO.succeed(
      mcp.routes ++ Routes(
        Method.GET / ""                        -> handler((r: Request) => home(r)),
        Method.GET / "authorize"               -> handler((r: Request) => authorize(r)),
        Method.GET / "login" / string("id")    -> handler((id: String, r: Request) => startLogin(id, r)),
        Method.GET / "callback" / string("id") -> handler((id: String, r: Request) => providerCallback(id, r)),
        Method.POST / "dev-login"              -> handler((r: Request) => devLogin(r)),
        Method.POST / "email" / "send"         -> handler((r: Request) => sendEmailLink(r)),
        Method.GET / "email" / "sign-in"       -> handler((r: Request) => emailLinkPage(r)),
        Method.POST / "email" / "sign-in"      -> handler((r: Request) => emailLinkSignIn(r)),
        Method.GET / "logout"                  -> handler((r: Request) => logout),
        // Linked from Google's consent screen, which requires one to publish the sign-in app.
        Method.GET / "privacy"                 -> handler(privacy),
        Method.GET / "admin"                   -> handler((r: Request) => admin(r, notice = None)),
        Method.POST / "admin" / "grants"       -> handler((r: Request) => changeGrant(r)),
      )
    )

  private val privacy: Response =
    Web.page(
      "Privacy",
      """<p>Sign-in at billdingsoftware.com lets you use Bill Frasure's small apps (OpenSpaces,
        |DistributedDiscussion and family apps) with one account.</p>
        |<p><strong>What sign-in keeps:</strong> your verified email address; when you sign in with
        |Google or GitHub, that account's id, and your GitHub username; when you last signed in; and
        |which apps you've been given access to. Google is asked only for your email address, GitHub
        |only for your email addresses and public profile.</p>
        |<p><strong>What the apps keep:</strong> what you put into them, such as OpenSpaces topics and
        |votes, or DistributedDiscussion recordings, which only that discussion's participants can hear.</p>
        |<p>Nothing is sold, shared with anyone else, or used for advertising. Sign-in uses cookies only
        |to keep you signed in. To have your data deleted, email bill@billdingsoftware.com.</p>""".stripMargin,
    )

  // ---- Who is signed in here ----

  private def centralEmail(request: Request): UIO[Option[String]] =
    core.now.map { t =>
      Web.cookieValue(request, CentralCookie)
        .flatMap(core.signer.verify[CentralSession](Purpose.Central, _).toOption)
        .filter(_.expiresAt >= t)
        .map(_.email)
    }

  private def centralCookie(email: String, t: Long): Cookie.Response =
    Web.cookie(CentralCookie, core.signer.sign(Purpose.Central, CentralSession(email, t + SessionSeconds)), SessionSeconds.seconds,
      core.secureCookies)

  // ---- Pages ----

  private def home(request: Request): UIO[Response] =
    centralEmail(request).flatMap {
      case Some(email) =>
        val adminLink = if core.isAdmin(email) then """<a class="button" href="/admin">Manage who can use what</a>""" else ""
        ZIO.succeed(Web.page("Signed in",
          s"""<p>You're signed in as <strong>${Web.escape(email)}</strong>.</p>$adminLink<a class="button" href="/logout">Sign out</a>"""))
      case None => loginPage(None, None, None)
    }

  /** An app asks to sign someone in. Codes only ever go to a registered app's own callback. */
  private def authorize(request: Request): UIO[Response] =
    val requested =
      for
        appName     <- Web.query(request, "app")
        redirectUri <- Web.query(request, "redirect_uri")
        state       <- Web.query(request, "state")
        app         <- core.app(appName)
        if app.callbackUrl == redirectUri
      yield (app, state)
    requested match
      case None =>
        ZIO.logWarning("Refused a sign-in request for an unknown app or address") @@ ZIOAspect.annotated("stage", "authorize") as
          Web.page("Can't sign in", "<p>That sign-in link isn't for an app this server knows.</p>", Status.BadRequest)
      case Some((app, state)) =>
        centralEmail(request).flatMap {
          case Some(email) => sendToApp(email, AppReturn(app.name, app.callbackUrl, state))
          case None        => loginPage(Some(AppReturn(app.name, app.callbackUrl, state)), None, app.preferredLogin)
        }

  private def loginPage(returnTo: Option[AppReturn], resume: Option[String], preferred: Option[String]): UIO[Response] =
    core.now.map { t =>
      val nonce   = Signer.randomNonce()
      val pending = core.signer.sign(Purpose.Pending, PendingLogin(returnTo, t + PendingSeconds, nonce, resume))
      // The app's preferred method first, marked; the rest below it.
      val (first, rest) = core.providers.partition(p => preferred.contains(p.id))
      val buttons = (first ++ rest).map(p =>
        val hint = if preferred.contains(p.id) then " (recommended)" else ""
        s"""<a class="button" href="/login/${p.id}?pending=${Web.encode(pending)}">Continue with ${Web.escape(p.label)}$hint</a>"""
      ).mkString
      val dev =
        if !core.config.devLogin then ""
        else
          s"""<form method="post" action="/dev-login">
             |  <p class="muted">Local development only: sign in as any email, optionally as a GitHub account too.</p>
             |  <input type="email" name="email" placeholder="someone@example.com" required>
             |  <input name="github" placeholder="GitHub login (optional)">
             |  <input type="hidden" name="pending" value="${Web.escape(pending)}">
             |  <button type="submit">Sign in</button>
             |</form>""".stripMargin
      val email =
        if core.mailer.isEmpty then ""
        else
          s"""<form method="post" action="/email/send">
             |  <p class="muted">${if buttons.isEmpty then "Sign in" else "Or sign in"} with a link sent to your email:</p>
             |  <input type="email" name="email" placeholder="you@example.com" autocomplete="email" required>
             |  <input type="hidden" name="pending" value="${Web.escape(pending)}">
             |  <button type="submit">Email me a sign-in link</button>
             |</form>""".stripMargin
      Web.page("Sign in", buttons + email + dev)
        .addCookie(Web.cookie(LoginCookie, nonce, PendingSeconds.seconds, core.secureCookies))
    }

  private def startLogin(providerId: String, request: Request): UIO[Response] =
    (core.provider(providerId), Web.query(request, "pending")) match
      case (Some(provider), Some(pending)) =>
        ZIO.succeed(Web.redirect(provider.authorizeUrl(state = pending, redirectUri = callbackUrl(provider))))
      case _ =>
        ZIO.succeed(Web.page("Can't sign in", """<p>That sign-in link is incomplete.</p><a class="button" href="/">Start over</a>""", Status.BadRequest))

  private def callbackUrl(provider: LoginProvider) = s"${core.authUrl}/callback/${provider.id}"

  private def providerCallback(providerId: String, request: Request): UIO[Response] =
    val result =
      for
        provider <- ZIO.fromOption(core.provider(providerId)).orElseFail("unknown sign-in method")
        _        <- Web.query(request, "error") match
                      case Some(error) => ZIO.fail(s"${provider.label} said: $error")
                      case None        => ZIO.unit
        code     <- ZIO.fromOption(Web.query(request, "code")).orElseFail("no code")
        pending  <- verifiedPending(request, Web.query(request, "state"))
        identity <- provider.exchange(code, callbackUrl(provider))
                      .mapError(_ => s"${provider.label} couldn't confirm who you are")
        _        <- core.identities.record(identity).mapError(_ => "couldn't save your sign-in. Try again in a minute")
      yield (identity.email, pending)
    finishLogin(result, stage = s"callback-$providerId")

  private def devLogin(request: Request): UIO[Response] =
    if !core.config.devLogin then ZIO.succeed(Response.status(Status.NotFound))
    else
      Web.form(request).flatMap { field =>
        val result =
          for
            email   <- ZIO.fromOption(field("email").map(Grant.normalizeEmail)).orElseFail("no email")
            pending <- verifiedPending(request, field("pending"))
            // Locally, pretend to have signed in with this GitHub account as well.
            _       <- ZIO.foreachDiscard(field("github"))(login =>
                         core.identities.record(VerifiedIdentity(email, "github", s"dev-$login", Some(login))).orElseFail("couldn't save the sign-in")
                       )
          yield (email, pending)
        finishLogin(result, stage = "dev-login")
      }

  // ---- Email sign-in links ----

  private val EmailPattern = "^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$".r

  /** Sends a sign-in link, if the address may use what it is signing in to. The reply is the same
    * whether or not a link went out, so the form can't be used to learn who has access.
    */
  private def sendEmailLink(request: Request): UIO[Response] =
    core.mailer match
      case None => ZIO.succeed(Response.status(Status.NotFound))
      case Some(mailer) =>
        Web.form(request).flatMap { field =>
          val checked =
            for
              email   <- ZIO.fromOption(field("email").map(Grant.normalizeEmail).filter(e => e.length <= 254 && EmailPattern.matches(e)))
                           .orElseFail("that doesn't look like an email address")
              pending <- verifiedPending(request, field("pending"))
            yield (email, pending)
          checked.foldZIO(
            reason =>
              ZIO.logWarning(s"Email sign-in refused: $reason") @@ ZIOAspect.annotated("stage", "email-send") as
                Web.page("Couldn't send a link", s"""<p>${Web.escape(reason.capitalize)}.</p><a class="button" href="/">Start over</a>""",
                  Status.BadRequest),
            (email, pending) =>
              for
                t       <- core.now
                allowed <- mayUse(email, pending)
                limit   <- if allowed then core.emailLimits.tryTake(email, t) else ZIO.succeed(Left("no access"))
                sent    <- limit match
                             case Left(reason) =>
                               ZIO.logInfo(s"Not sending a sign-in link: $reason") @@ ZIOAspect.annotated("stage", "email-send") as true
                             case Right(()) =>
                               val token = core.signer.sign(Purpose.EmailLink,
                                 EmailLink(email, pending.app, pending.resume, t + EmailLinkSeconds, Signer.randomNonce(), pending.browserNonce))
                               val what  = pending.app.fold("Billding Software")(_.app)
                               mailer.send(email, s"Sign in to $what",
                                 s"""Here's your link to sign in to $what as $email:
                                    |
                                    |${core.authUrl}/email/sign-in?token=${Web.encode(token)}
                                    |
                                    |It works once, for the next ${EmailLinkSeconds / 60} minutes. If you didn't ask for it, ignore
                                    |this email: nobody can sign in as you without the link.
                                    |""".stripMargin)
                                 .as(true)
                                 .catchAll(_ => ZIO.succeed(false))
                                 .tap(ok => ZIO.when(ok)(ZIO.logInfo("Sent a sign-in link") @@ ZIOAspect.annotated("stage", "email-send")))
              yield
                if sent then
                  Web.page("Check your email",
                    s"""<p>If <strong>${Web.escape(email)}</strong> can use this, a sign-in link is on its way. It works for
                       |${EmailLinkSeconds / 60} minutes, in any browser.</p>
                       |<p class="muted">Nothing after a few minutes? Check your spam folder.</p>""".stripMargin)
                else
                  Web.page("Couldn't send a link",
                    """<p>Sending email isn't working right now. Try another way to sign in, or try again in a few minutes.</p>
                      |<a class="button" href="/">Start over</a>""".stripMargin, Status.ServiceUnavailable),
          )
        }

  /** Whether `email` may use what this sign-in is for: the app, the app whose MCP access is being
    * authorized, or, signing in to the auth server itself, anything at all.
    */
  private def mayUse(email: String, pending: PendingLogin): UIO[Boolean] =
    val mcpApp = pending.resume.flatMap(r => URL.decode(r).toOption).flatMap(_.queryParam("resource")).flatMap(core.appForResource)
    val check: Task[Boolean] = (pending.app, mcpApp) match
      case (Some(returnTo), _) => core.app(returnTo.app).fold(ZIO.succeed(false))(core.allows(email, _))
      case (None, Some(app))   => core.allows(email, app)
      case (None, None)        => if core.isAdmin(email) then ZIO.succeed(true) else core.grants.targetsFor(email).map(_.nonEmpty)
    check.catchAllCause(cause =>
      ZIO.logErrorCause("Couldn't check access for an email sign-in", cause) @@ ZIOAspect.annotated("stage", "email-send") as false
    )

  private def emailLink(raw: Option[String]): IO[String, EmailLink] =
    for
      t    <- core.now
      link <- ZIO.fromEither(raw.toRight("no link").flatMap(core.signer.verify[EmailLink](Purpose.EmailLink, _)))
      _    <- ZIO.fail("the link has expired").unless(link.expiresAt >= t)
    yield link

  private val badLink =
    Web.page("That link doesn't work",
      """<p>It may have expired or already been used. Sign-in links work once, for a short time.</p>
        |<a class="button" href="/">Get a new one</a>""".stripMargin, Status.BadRequest)

  /** What the emailed link opens. Signing in takes a click, so a mail scanner that fetches links
    * can't use the link up (or sign anyone in).
    */
  private def emailLinkPage(request: Request): UIO[Response] =
    emailLink(Web.query(request, "token")).fold(
      _ => badLink,
      link =>
        Web.page("Sign in",
          s"""<p>Sign in as <strong>${Web.escape(link.email)}</strong>${link.app.fold("")(a => s" to ${Web.escape(a.app)}")}?</p>
             |<form method="post" action="/email/sign-in">
             |  <input type="hidden" name="token" value="${Web.escape(Web.query(request, "token").getOrElse(""))}">
             |  <button type="submit">Sign in</button>
             |</form>""".stripMargin),
    )

  /** Finishes an emailed sign-in, in whatever browser opened the link: reading email on a phone is
    * the usual case. (Unlike the other methods, the browser that asked isn't required, so someone
    * could send you a link to *their* account; the page names the account before you click.)
    *
    * In the browser that asked, it carries on to the app as any sign-in does. In another browser
    * the app has no record of the sign-in (its state cookie is in the first browser), so it lands
    * on the app's front page instead, whose own sign-in then completes at once.
    */
  private def emailLinkSignIn(request: Request): UIO[Response] =
    Web.form(request).flatMap { field =>
      emailLink(field("token")).either.flatMap {
        case Left(reason) => finishLogin(ZIO.fail(reason), stage = "email-sign-in")
        case Right(link) =>
          val result =
            for
              fresh <- core.firstUse(link.nonce, link.expiresAt)
              _     <- ZIO.fail("the link was already used").unless(fresh)
              _     <- core.identities.record(VerifiedIdentity(link.email, "email", link.email, None))
                         .orElseFail("couldn't save your sign-in. Try again in a minute")
            yield (link.email, PendingLogin(link.app, link.expiresAt, link.browserNonce, link.resume))
          finishLogin(result, stage = "email-sign-in",
            otherBrowser = !Web.cookieValue(request, LoginCookie).contains(link.browserNonce))
      }
    }

  /** The sign-in this browser started here, unexpired. */
  private def verifiedPending(request: Request, raw: Option[String]): IO[String, PendingLogin] =
    for
      t       <- core.now
      value   <- ZIO.fromOption(raw).orElseFail("the sign-in request is missing")
      pending <- ZIO.fromEither(core.signer.verify[PendingLogin](Purpose.Pending, value))
      _       <- ZIO.fail("the sign-in took too long").unless(pending.expiresAt >= t)
      _       <- ZIO.fail("the sign-in started in another browser").unless(Web.cookieValue(request, LoginCookie).contains(pending.browserNonce))
    yield pending

  private def finishLogin(result: IO[String, (String, PendingLogin)], stage: String, otherBrowser: Boolean = false): UIO[Response] =
    result.foldZIO(
      reason =>
        ZIO.logWarning(s"Sign-in failed: $reason") @@ ZIOAspect.annotated("stage", stage) as
          Web.page("Couldn't sign you in", s"""<p>${Web.escape(reason.capitalize)}.</p><a class="button" href="/">Start over</a>""",
            Status.BadRequest),
      (email, pending) =>
        for
          t        <- core.now
          _        <- ZIO.logInfo("Signed in") @@ ZIOAspect.annotated("stage", stage)
          response <- (pending.app, pending.resume) match
                        case (Some(returnTo), _) if otherBrowser =>
                          ZIO.succeed(Web.redirect(returnTo.redirectUri.stripSuffix(CallbackPath) + "/"))
                        case (Some(returnTo), _) => sendToApp(email, returnTo)
                        // Back to the MCP authorization that needed a sign-in: only ever that path.
                        case (None, Some(resume)) if resume.startsWith("/oauth/authorize?") => ZIO.succeed(Web.redirect(resume))
                        case _                   => ZIO.succeed(Web.redirect("/"))
        yield response.addCookie(centralCookie(email, t)).addCookie(Web.clearCookie(LoginCookie, core.secureCookies)),
    )

  private def sendToApp(email: String, returnTo: AppReturn): UIO[Response] =
    core.app(returnTo.app) match
      case Some(app) if app.callbackUrl == returnTo.redirectUri =>
        core.issueCode(email, app).map(code =>
          Web.redirect(s"${app.callbackUrl}?code=${Web.encode(code)}&state=${Web.encode(returnTo.state)}")
        )
      case _ => ZIO.succeed(Web.page("Can't sign in", "<p>That app isn't known here.</p>", Status.BadRequest))

  private val logout: Response =
    Web.page("Signed out", """<p>You're signed out.</p><a class="button" href="/">Sign in again</a>""")
      .addCookie(Web.clearCookie(CentralCookie, core.secureCookies))

  // ---- Admin: who can use what ----

  private def adminEmail(request: Request): UIO[Option[String]] =
    centralEmail(request).map(_.filter(core.isAdmin))

  private def admin(request: Request, notice: Option[String]): UIO[Response] =
    adminEmail(request).flatMap {
      case None => ZIO.succeed(Web.page("Not available", """<p>Sign in as an admin to manage access.</p><a class="button" href="/">Sign in</a>""", Status.Forbidden))
      case Some(email) =>
        for
          t      <- core.now
          csrf    = core.signer.sign(Purpose.Csrf, CsrfToken(email, t + PendingSeconds))
          grants <- core.grants.all.either
        yield
          val rows = grants match
            case Left(_) => "<p>Couldn't read the grants. Check the logs.</p>"
            case Right(Nil) => """<p class="muted">No grants yet.</p>"""
            case Right(list) =>
              list.map(g =>
                s"""<tr><td>${Web.escape(g.email)}<br><span class="muted">${Web.escape(g.target)}</span></td>
                   |<td><form method="post" action="/admin/grants">
                   |  <input type="hidden" name="csrf" value="${Web.escape(csrf)}">
                   |  <input type="hidden" name="action" value="remove">
                   |  <input type="hidden" name="email" value="${Web.escape(g.email)}">
                   |  <input type="hidden" name="target" value="${Web.escape(g.target)}">
                   |  <button type="submit">Remove</button>
                   |</form></td></tr>""".stripMargin
              ).mkString("<table>", "", "</table>")
          Web.page(
            "Who can use what",
            notice.fold("")(n => s"<p><strong>${Web.escape(n)}</strong></p>") +
              s"""<form method="post" action="/admin/grants">
                 |  <input type="hidden" name="csrf" value="${Web.escape(csrf)}">
                 |  <input type="hidden" name="action" value="add">
                 |  <input type="email" name="email" placeholder="their email" required>
                 |  <input name="target" placeholder="group:family, app:openspaces or all" required>
                 |  <button type="submit">Grant</button>
                 |</form>
                 |<p class="muted">Admins (${Web.escape(core.config.admins.toList.sorted.mkString(", "))}) can use everything.</p>
                 |$rows
                 |<a class="button" href="/">Back</a>""".stripMargin,
          )
    }

  private def changeGrant(request: Request): UIO[Response] =
    adminEmail(request).flatMap {
      case None => ZIO.succeed(Response.status(Status.Forbidden))
      case Some(adminEmail) =>
        for
          t      <- core.now
          field  <- Web.form(request)
          csrfOk  = field("csrf").flatMap(core.signer.verify[CsrfToken](Purpose.Csrf, _).toOption)
                      .exists(c => c.email == adminEmail && c.expiresAt >= t)
          result <- (csrfOk, field("action"), field("email"), field("target")) match
                      case (false, _, _, _) => ZIO.succeed(Some("That form expired. Try again."))
                      case (true, Some(action @ ("add" | "remove")), Some(email), Some(target)) =>
                        Grant.problem(email, target) match
                          case Some(problem) => ZIO.succeed(Some(problem.capitalize + "."))
                          case None =>
                            val change =
                              if action == "add" then core.grants.add(email, target, adminEmail)
                              else core.grants.remove(email, target)
                            change.as(None).catchAll(_ => ZIO.succeed(Some("Couldn't save that. Check the logs.")))
                      case _ => ZIO.succeed(Some("Fill in an email and a target."))
          response <- result match
                        // Redirect after a successful change, so a reload doesn't resubmit it.
                        case None        => ZIO.logInfo("Grants changed") @@ ZIOAspect.annotated("stage", "admin") as Web.redirect("/admin")
                        case Some(error) => admin(request, Some(error))
        yield response
    }
