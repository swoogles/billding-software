package com.billding.platform.auth

import com.billding.platform.hosting.{Gatekeeper, HostConfig, HostedApp, SignedInUser}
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

  /** An email is checked as is; a GitHub login through the emails that have signed in with it. */
  override def hasGrant(app: HostedApp, who: String): UIO[Boolean] =
    core.app(app.name).fold(ZIO.succeed(false)) { registered =>
      val emails =
        if who.contains('@') then ZIO.succeed(List(who))
        else core.identities.people.map(_.filter(_.githubLogin.exists(_.equalsIgnoreCase(who))).map(_.email))
      emails.flatMap(ZIO.exists(_)(core.hasGrant(_, registered))).tapErrorCause(cause =>
        ZIO.logWarningCause("Couldn't look up a grant; treating as not granted", cause)
          @@ ZIOAspect.annotated("stage", "gate-has-grant") @@ ZIOAspect.annotated("app", app.name)
      ).orElseSucceed(false)
    }

  override def mcpRoutes(config: HostConfig, apps: List[(HostedApp, Routes[Any, Response])]) =
    McpDirectory(core, config, apps).routes

  def protect(app: HostedApp, publicUrl: String, routes: Routes[Any, Response]): Routes[Any, Response] =
    val registered = core.app(app.name).getOrElse(
      throw IllegalStateException(s"App ${app.name} is members-only but isn't registered with the auth server")
    )
    val appRoutes = routes.toHandler
    Routes(
      RoutePattern.any -> Handler.fromFunctionHandler[Request] { request =>
        val path = request.path.encode
        def forwardAs(result: UIO[Either[Response, String]], writes: Set[String] = Set.empty, location: Boolean = false) =
          Handler.fromZIO(result.flatMap {
            case Right(email) =>
              // The GitHub account linked to this person, if any, so apps can prefer it, and the name
              // they go by.
              val profile = core.identities.loginAndName(email).option.map(_.getOrElse((None, None)))
              // In a members-only app everyone let through holds a grant; only SignedIn apps ask.
              val granted =
                if !registered.anyoneSignedIn then ZIO.succeed(true)
                else core.hasGrant(email, registered).tapErrorCause(cause =>
                  ZIO.logWarningCause("Couldn't check the grant; treating as not granted", cause)
                    @@ ZIOAspect.annotated("stage", "gate-grant") @@ ZIOAspect.annotated("app", app.name)
                ).orElseSucceed(false)
              profile.zipPar(granted).map((login, name, g) => Right((email, (login, name), g)))
            case Left(denied) => ZIO.succeed(Left(denied))
          }).flatMap {
            case Right((email, (githubLogin, name), granted)) =>
              appRoutes.contramap[Request] { original =>
                val verified = SignedInUser.claim(original, email, githubLogin, granted, admin = core.isAdmin(email), name = name)
                val scoped = if writes.isEmpty then verified else verified.addHeader(SignedInUser.McpWritesHeader, writes.mkString(","))
                if location then scoped.addHeader(SignedInUser.McpLocationHeader, "true") else scoped
              }.mapZIO { response =>
                // The app says this person is waiting for it: note it for the admin page.
                if response.headers.get(SignedInUser.AccessRequestHeader).isEmpty then ZIO.succeed(response)
                else
                  core.identities.requestAccess(email, app.name).ignoreLogged
                    .as(response.removeHeader(SignedInUser.AccessRequestHeader))
              }
            case Left(denied)                => Handler.succeed(denied)
          }
        registered.mcpResource match
          // MCP: bearer tokens only, never the browser's cookie.
          case Some(resource) if path == ResourceMetaPath || path == s"$ResourceMetaPath$McpPath" =>
            Handler.succeed(resourceMetadata(resource))
          case Some(resource) if path == McpPath || path.startsWith(s"$McpPath/") =>
            if request.method == Method.OPTIONS then Handler.succeed(Web.cors(Response.status(Status.NoContent)))
            else Handler.fromZIO(checkBearer(request, registered, resource)).flatMap {
              case Left(response) => Handler.succeed(response)
              case Right(grant) => forwardAs(ZIO.succeed(Right(grant.email)), grant.writes.getOrElse(Set.empty), grant.location.contains(true))
            }.map(Web.cors)
          case _ =>
            path match
              case CallbackPath => Handler.fromZIO(callback(request, registered))
              case LogoutPath   => Handler.succeed(logout(registered, request))
              // Signed in: straight back. Not: sign-in returns here, and then back.
              case SignInPath   =>
                Handler.fromZIO(check(request, registered).map {
                  case Right(_)     => Web.redirect(safeReturn(Web.query(request, "return").getOrElse("/")))
                  case Left(denied) => denied
                })
              case AdminPath    => Handler.succeed(Response.seeOther(URL.decode(s"${core.authUrl}/admin").toOption.get))
              case open if app.publicPaths.contains(open) =>
                appRoutes.contramap[Request](SignedInUser.stripClaims)
              case _ if app.openToVisitors =>
                Handler.fromZIO(hasSession(request, registered)).flatMap { signedIn =>
                  if signedIn then forwardAs(check(request, registered))
                  else appRoutes.contramap[Request](SignedInUser.stripClaims)
                }
              case _            => forwardAs(check(request, registered))
      }
    )

  /** RFC 9728: where this app's MCP server gets its tokens. */
  private def resourceMetadata(resource: String): Response =
    import zio.json.*
    import zio.json.ast.Json
    Web.cors(Web.json(Json.Obj(
      "resource"                 -> Json.Str(resource),
      "authorization_servers"    -> Json.Arr(Json.Str(core.authUrl)),
      "bearer_methods_supported" -> Json.Arr(Json.Str("header")),
    ).toJson))

  /** An MCP call: a bearer token issued for exactly this app's MCP URL, unexpired, from someone
    * who (still) has a grant for the app.
    */
  private def checkBearer(request: Request, app: RegisteredApp, resource: String): UIO[Either[Response, McpGrant]] =
    val metadataUrl = resource.stripSuffix(McpPath) + ResourceMetaPath + McpPath
    def unauthorized(error: Option[String]) =
      Response.status(Status.Unauthorized).addHeader(Header.Custom(
        "WWW-Authenticate",
        s"""Bearer resource_metadata="$metadataUrl"""" + error.fold("")(e => s""", error="invalid_token", error_description="$e""""),
      ))
    val bearer = request.headers.get("Authorization").filter(_.regionMatches(true, 0, "Bearer ", 0, 7)).map(_.drop(7).trim)
    bearer match
      case None => ZIO.succeed(Left(unauthorized(None)))
      case Some(token) =>
        core.now.flatMap { t =>
          core.signer.verify[McpGrant](Purpose.Access, token) match
            case Left(_) => ZIO.succeed(Left(unauthorized(Some("unrecognized token"))))
            case Right(grant) if grant.resource != resource =>
              ZIO.logWarning("MCP token for another app") @@ ZIOAspect.annotated("app", app.name) @@ ZIOAspect.annotated("stage", "mcp-audience") as
                Left(unauthorized(Some("this token is for another app")))
            case Right(grant) if grant.expiresAt < t => ZIO.succeed(Left(unauthorized(Some("the token expired"))))
            case Right(grant) =>
              core.allows(grant.email, app)
                .map(allowed => if allowed then Right(grant) else Left(Web.jsonError(Status.Forbidden, "insufficient_scope", "access was revoked")))
                .catchAll(_ => ZIO.succeed(Left(Web.jsonError(Status.ServiceUnavailable, "temporarily_unavailable", "couldn't check access"))))
        }

  /** Whether the request carries a live session for this app (whatever the person may do). */
  private def hasSession(request: Request, app: RegisteredApp): UIO[Boolean] =
    core.now.map { t =>
      Web.cookieValue(request, SessionCookie).map(core.signer.verify[AppSession](Purpose.Session, _)) match
        case Some(Right(session)) => session.app == app.name && session.expiresAt >= t
        case _                    => false
    }

  /** The signed-in email if this request may go through, else the response to send instead. */
  private def check(request: Request, app: RegisteredApp): UIO[Either[Response, String]] =
    core.now.flatMap { t =>
      Web.cookieValue(request, SessionCookie).map(core.signer.verify[AppSession](Purpose.Session, _)) match
        case Some(Right(session)) if session.app == app.name && session.expiresAt >= t =>
          core.allows(session.email, app)
            .flatMap(allowed =>
              if allowed then ZIO.succeed(Right(session.email))
              // Noted for the admin page, which offers to let them in with one tap.
              else core.identities.requestAccess(session.email, app.name).ignore.as(Left(forbidden(session.email, app)))
            )
            .catchAll(_ =>
              ZIO.succeed(Left(Web.page("Something went wrong", "<p>Couldn't check your access. Try again in a minute.</p>", Status.ServiceUnavailable)))
            )
        case _ => signIn(request, app, t).map(Left(_))
    }

  /** A browser loading a page, as opposed to a page's own fetch or XHR. */
  private def isPageLoad(request: Request): Boolean =
    request.method == Method.GET && (request.headers.get("Sec-Fetch-Mode") match
      case Some(mode) => mode == "navigate"
      // Older browsers don't send Sec-Fetch-Mode: go by what the request accepts.
      case None => request.headers.get("Accept").exists(_.contains("text/html")))

  /** Off to the auth server, remembering where to come back to. Only page loads are redirected:
    * a page's own requests get a 401 it can act on (a fetch can't follow a redirect to another
    * origin's sign-in page anyway).
    */
  private def signIn(request: Request, app: RegisteredApp, t: Long): UIO[Response] =
    if !isPageLoad(request) then ZIO.succeed(Response.status(Status.Unauthorized))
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
          email    <- core.redeemCode(code, app, app.callbackUrl)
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

  /** Signs out everywhere, naming the app so "Sign in again" comes back to it. */
  private def logout(app: RegisteredApp, request: Request): Response =
    val next = if app.name == Launcher.Name && Web.query(request, "next").contains("location") then "&next=location" else ""
    Web.redirect(s"${core.authUrl}/logout?app=${Web.encode(app.name)}$next").addCookie(Web.clearCookie(SessionCookie, core.secureCookies))

  private def forbidden(email: String, app: RegisteredApp): Response =
    Web.page(
      "No access yet",
      s"""<p>You're signed in as <strong>${Web.escape(email)}</strong>, which doesn't have access to this app.</p>
         |<p>Bill can see that you asked, and can let you in. Or sign in with another account.</p>
         |<a class="button" href="$LogoutPath">Sign out</a>""".stripMargin,
      Status.Forbidden,
    )

  /** Only a path on this app: never another site (`//evil.example`) or a scheme. */
  private def safeReturn(returnTo: String): String =
    if returnTo.startsWith("/") && !returnTo.startsWith("//") && !returnTo.startsWith("/\\") then returnTo else "/"
