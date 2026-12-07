package com.billding.platform.auth

import com.billding.platform.hosting.{Gatekeeper, HostedApp, SignedInUser}
import zio.*
import zio.http.*

/** Puts a members-only app behind central sign-in.
  *
  *   - With no session for this app, a page load goes to the auth server, which signs the person
  *     in (or sees they already are) and sends them back to /auth/callback with a one-time code.
  *   - The callback trades the code for this app's own session cookie, host-only, so no other
  *     app ever sees it.
  *   - Every request then checks the session and the person's grants. Who they are reaches the
  *     app as [[SignedInUser]].
  */
final class AuthGate(core: AuthCore) extends Gatekeeper:
  import AuthCore.*

  def protect(app: HostedApp, groups: Set[String], publicUrl: String, routes: Routes[Any, Response]): Routes[Any, Response] =
    val registered = core.app(app.name).getOrElse(
      throw IllegalStateException(s"App ${app.name} is members-only but isn't registered with the auth server")
    )
    val appRoutes = routes.toHandler
    Routes(
      RoutePattern.any -> Handler.fromFunctionHandler[Request] { request =>
        request.path.encode match
          case CallbackPath => Handler.fromZIO(callback(request, registered))
          case LogoutPath   => Handler.succeed(logout)
          case _            => Handler.fromFunctionZIO[Request](check(_, registered)).flatMap {
                                 case Right(email) => appRoutes.contramap[Request](_.addHeader(SignedInUser.HeaderName, email))
                                 case Left(denied) => Handler.succeed(denied)
                               }
      }
    )

  /** The signed-in email if this request may go through, else the response to send instead. */
  private def check(request: Request, app: RegisteredApp): UIO[Either[Response, String]] =
    core.now.flatMap { t =>
      Web.cookieValue(request, SessionCookie).map(core.signer.verify[AppSession](Purpose.Session, _)) match
        case Some(Right(session)) if session.app == app.name && session.expiresAt >= t =>
          core.allows(session.email, app.name, app.groups)
            .map(allowed => if allowed then Right(session.email) else Left(forbidden(session.email, app)))
            .catchAll(_ =>
              ZIO.succeed(Left(Web.page("Something went wrong", "<p>Couldn't check your access. Try again in a minute.</p>", Status.ServiceUnavailable)))
            )
        case _ => signIn(request, app, t).map(Left(_))
    }

  /** Off to the auth server, remembering where to come back to. Only page loads are redirected:
    * other requests get a 401 the page's code can act on.
    */
  private def signIn(request: Request, app: RegisteredApp, t: Long): UIO[Response] =
    if request.method != Method.GET then ZIO.succeed(Response.status(Status.Unauthorized))
    else
      val nonce    = Signer.randomNonce()
      val returnTo = request.url.relative.encode
      val state    = core.signer.sign(Purpose.State, AppState(returnTo, nonce, t + PendingSeconds))
      val location =
        s"${core.authUrl}/authorize?app=${Web.encode(app.name)}&redirect_uri=${Web.encode(app.callbackUrl)}&state=${Web.encode(state)}"
      ZIO.succeed(Web.redirect(location).addCookie(Web.cookie(StateCookie, nonce, PendingSeconds.seconds, core.secureCookies)))

  private def callback(request: Request, app: RegisteredApp): UIO[Response] =
    core.now.flatMap { t =>
      val result =
        for
          code     <- ZIO.fromOption(Web.query(request, "code")).orElseFail("no code")
          rawState <- ZIO.fromOption(Web.query(request, "state")).orElseFail("no state")
          state    <- ZIO.fromEither(core.signer.verify[AppState](Purpose.State, rawState))
          _        <- ZIO.fail("the sign-in took too long").unless(state.expiresAt >= t)
          _        <- ZIO.fail("the sign-in started in another browser").unless(Web.cookieValue(request, StateCookie).contains(state.nonce))
          email    <- core.redeemCode(code, app)
        yield (email, state.returnTo)
      result.foldZIO(
        reason =>
          ZIO.logWarning(s"Sign-in callback refused: $reason")
            @@ ZIOAspect.annotated("app", app.name) @@ ZIOAspect.annotated("stage", "app-callback") as
            Web.page("Couldn't sign you in", s"<p>${Web.escape(reason.capitalize)}.</p><p><a href=\"/\">Try again</a></p>", Status.BadRequest),
        (email, returnTo) =>
          ZIO.logInfo(s"Signed in to ${app.name}") @@ ZIOAspect.annotated("app", app.name) as
            Web.redirect(safeReturn(returnTo))
              .addCookie(Web.cookie(SessionCookie, core.signer.sign(Purpose.Session, AppSession(email, app.name, t + SessionSeconds)),
                SessionSeconds.seconds, core.secureCookies))
              .addCookie(Web.clearCookie(StateCookie, core.secureCookies)),
      )
    }

  private val logout: Response =
    Web.redirect(s"${core.authUrl}/logout").addCookie(Web.clearCookie(SessionCookie, core.secureCookies))

  private def forbidden(email: String, app: RegisteredApp): Response =
    Web.page(
      "No access yet",
      s"""<p>You're signed in as <strong>${Web.escape(email)}</strong>, which doesn't have access to this app.</p>
         |<p>Ask Bill to add you, or sign in with another account.</p>
         |<a class="button" href="$LogoutPath">Sign out</a>""".stripMargin,
      Status.Forbidden,
    )

  /** Only a path on this app: never another site (`//evil.example`) or a scheme. */
  private def safeReturn(returnTo: String): String =
    if returnTo.startsWith("/") && !returnTo.startsWith("//") && !returnTo.startsWith("/\\") then returnTo else "/"
