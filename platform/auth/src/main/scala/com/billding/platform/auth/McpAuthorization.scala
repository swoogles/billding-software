package com.billding.platform.auth

import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json

/** The auth server as the OAuth 2.1 authorization server for every app's MCP server (the MCP
  * authorization spec).
  *
  * An MCP client finds this server from an app's protected resource metadata, registers (DCR) or
  * names its metadata document (CIMD), and sends the person to `/oauth/authorize` with PKCE and
  * the app's MCP URL as `resource`. The person signs in centrally (once, as for any app), approves
  * on a consent page, and the client trades the one-time code for an access token (1 hour) and a
  * refresh token (30 days). Both are bound to that one app's MCP URL: no other app's gate accepts
  * them. Grants are checked when the code is issued, on every refresh, and on every MCP call.
  */
final class McpAuthorization(
  core: AuthCore,
  clients: ClientResolver,
  centralEmail: Request => UIO[Option[String]],
  /** The sign-in page for the app, resuming the given `/oauth/authorize?...` path once signed in. */
  loginPage: (String, RegisteredApp) => UIO[Response],
):
  import AuthCore.*

  private val issuer = core.authUrl

  val metadata: String = Json.Obj(
    "issuer"                                         -> Json.Str(issuer),
    "authorization_endpoint"                         -> Json.Str(s"$issuer/oauth/authorize"),
    "token_endpoint"                                 -> Json.Str(s"$issuer/oauth/token"),
    "registration_endpoint"                          -> Json.Str(s"$issuer/oauth/register"),
    "response_types_supported"                       -> Json.Arr(Json.Str("code")),
    "grant_types_supported"                          -> Json.Arr(Json.Str("authorization_code"), Json.Str("refresh_token")),
    "code_challenge_methods_supported"               -> Json.Arr(Json.Str("S256")),
    "token_endpoint_auth_methods_supported"          -> Json.Arr(Json.Str("none")),
    "client_id_metadata_document_supported"          -> Json.Bool(true),
    "authorization_response_iss_parameter_supported" -> Json.Bool(true),
  ).toJson

  val routes: Routes[Any, Nothing] =
    Routes(
      Method.GET / ".well-known" / "oauth-authorization-server"     -> handler(Web.cors(Web.json(metadata))),
      Method.OPTIONS / ".well-known" / "oauth-authorization-server" -> handler(Web.cors(Response.ok)),
      Method.POST / "oauth" / "register"                            -> handler((r: Request) => register(r)),
      Method.OPTIONS / "oauth" / "register"                         -> handler(Web.cors(Response.ok)),
      Method.GET / "oauth" / "authorize"                            -> handler((r: Request) => authorize(r)),
      Method.POST / "oauth" / "authorize"                           -> handler((r: Request) => decide(r)),
      Method.POST / "oauth" / "token"                               -> handler((r: Request) => token(r)),
      Method.OPTIONS / "oauth" / "token"                            -> handler(Web.cors(Response.ok)),
    )

  // ---- Registration (RFC 7591) ----

  private def register(request: Request): UIO[Response] =
    request.body.asString.orElseSucceed("").map { body =>
      body.fromJson[Json.Obj].left.map(_ => "the body must be a JSON object").flatMap(clients.register) match
        case Left(message) => Web.cors(Web.jsonError(Status.BadRequest, "invalid_client_metadata", message))
        case Right((clientId, registered)) =>
          Web.cors(Web.json(Json.Obj(
            "client_id"                  -> Json.Str(clientId),
            "client_name"                -> registered.clientName.fold[Json](Json.Null)(Json.Str(_)),
            "redirect_uris"              -> Json.Arr(Chunk.fromIterable(registered.redirectUris).map(Json.Str(_))),
            "token_endpoint_auth_method" -> Json.Str("none"),
            "grant_types"                -> Json.Arr(Json.Str("authorization_code"), Json.Str("refresh_token")),
            "response_types"             -> Json.Arr(Json.Str("code")),
          ).toJson, Status.Created))
    }

  // ---- Authorization: sign in, then consent ----

  private def refuse(stage: String, reason: String, fields: (String, String)*)(page: Response): UIO[Response] =
    fields.foldLeft(ZIO.logWarning(s"MCP authorization refused: $reason") @@ ZIOAspect.annotated("stage", stage))(
      (log, field) => log @@ ZIOAspect.annotated(field._1, field._2)
    ).as(page)

  private def authorize(request: Request): UIO[Response] =
    val q = (name: String) => Web.query(request, name).map(_.trim)
    (q("client_id"), q("redirect_uri")) match
      case (Some(clientId), Some(redirectUri)) =>
        clients.resolve(clientId).either.flatMap {
          // Without a trusted client and redirect URI, never redirect: show the error instead.
          case Left(message) =>
            refuse("resolve-client", message, "client_id" -> clientId)(
              Web.page("Can't sign in", s"<p>This app isn't recognized: ${Web.escape(message)}.</p>", Status.BadRequest))
          case Right(client) if !client.allowsRedirect(redirectUri) =>
            refuse("check-redirect", "redirect URI not registered", "client_id" -> clientId, "redirect_uri" -> redirectUri)(
              Web.page("Can't sign in", "<p>This app asked to return to an address it didn't register.</p>", Status.BadRequest))
          case Right(client) =>
            val back = errorRedirect(redirectUri, q("state"))
            val app  = q("resource").flatMap(core.appForResource)
            if !q("response_type").contains("code") then ZIO.succeed(back("unsupported_response_type", "only the code flow is supported"))
            else if !q("code_challenge_method").contains("S256") || q("code_challenge").isEmpty then
              ZIO.succeed(back("invalid_request", "PKCE with S256 is required"))
            else if app.isEmpty then
              // Every token is for one app's MCP server, so the client must say which.
              refuse("check-resource", "no MCP server at that resource", "resource" -> q("resource").getOrElse(""))(
                back("invalid_target", "resource must be the MCP URL of an app served here"))
            else
              centralEmail(request).flatMap {
                case None => loginPage(s"/oauth/authorize?${request.url.queryParams.encode.stripPrefix("?")}", app.get)
                case Some(email) =>
                  val target = app.get
                  core.allows(email, target).orElseSucceed(false).flatMap { allowed =>
                    if !allowed then
                      refuse("check-grant", "no grant for the app", "app" -> target.name)(
                        back("access_denied", s"$email doesn't have access to ${target.name}"))
                    else
                      core.now.map { t =>
                        val pending = McpConsentRequest(
                          email, client.clientId, client.name, redirectUri, q("code_challenge").get, target.mcpResource.get,
                          target.name, q("scope"), q("state"), t + PendingSeconds, Signer.randomNonce(),
                        )
                        consent(core.signer.sign(Purpose.McpRequest, pending), pending)
                          .addCookie(Cookie.Response(
                            ConsentCookie, pending.browserNonce, path = Some(Path.root / "oauth"), maxAge = Some(PendingSeconds.seconds),
                            isSecure = core.secureCookies, isHttpOnly = true, sameSite = Some(Cookie.SameSite.Strict),
                          ))
                      }
                  }
              }
        }
      case _ => ZIO.succeed(Web.page("Can't sign in", "<p>The sign-in request is missing its client or return address.</p>", Status.BadRequest))

  // Bind consent to named actions. Existing tokens and future actions never inherit write access.
  // Each is offered on the root and on the direct endpoints of the apps that use it: "Add to
  // family lists" is List's list_add_items and Feasts' feasts_prepare_groceries with add=true.
  private def actions(app: String) =
    List(
      ("sayings_add_saying", "Add family sayings", Set("sayings")),
      ("help_record_check_in", "Save private Help check-ins", Set("help")),
      ("list_add_items", "Add to family lists", Set("list", "feasts")),
    ).collect { case (key, label, apps) if app == Launcher.Name || apps(app) => key -> label }

  private def consent(request: String, pending: McpConsentRequest): Response =
    val access =
      if pending.app == Launcher.Name then
        "This connection can list your apps and read data across the apps you can access, including future grants. " +
          "This may include private check-ins, family records and personal documents."
      else "This connection can only reach this one app."
    val choices = actions(pending.app).map { (key, label) =>
      s"""<p><label><input type="checkbox" name="$key" value="yes" style="width:auto"> $label (optional)</label></p>"""
    }.mkString
    val locationChoice = if pending.app == Launcher.Name then
      """<p><label class="choice"><input type="checkbox" name="location" value="yes"> Read my latest precise location when I share it (optional)</label></p>"""
    else ""
    val returnHost = scala.util.Try(java.net.URI(pending.redirectUri).getHost).toOption.flatMap(Option(_)).getOrElse(pending.redirectUri)
    Web.page(
      s"Allow ${pending.clientName}?",
      s"""<p><strong>${Web.escape(pending.clientName)}</strong> wants to use <strong>${Web.escape(pending.app)}</strong>
         |as <strong>${Web.escape(pending.email)}</strong>.</p>
         |<p class="muted">$access It will return to <code>${Web.escape(returnHost)}</code>.</p>
         |<form method="post" action="/oauth/authorize">
         |  <input type="hidden" name="request" value="${Web.escape(request)}">
         |  $choices$locationChoice
         |  <button type="submit" name="decision" value="approve">Allow</button>
         |  <button type="submit" name="decision" value="deny">Cancel</button>
         |</form>""".stripMargin,
    )

  private def decide(request: Request): UIO[Response] =
    Web.form(request).flatMap { field =>
      field("request").map(core.signer.verify[McpConsentRequest](Purpose.McpRequest, _)) match
        case Some(Right(pending)) =>
          for
            t       <- core.now
            email   <- centralEmail(request)
            response <-
              if pending.expiresAt < t then
                ZIO.succeed(Web.page("Sign-in expired", "<p>That took too long. Start again from your app.</p>", Status.BadRequest))
              else if !Web.cookieValue(request, ConsentCookie).contains(pending.browserNonce) || !email.contains(pending.email) then
                // Not the browser, or not the person, that was shown the consent page.
                ZIO.succeed(Web.page("Can't sign in", "<p>Start the sign-in again from your app, in this browser.</p>", Status.BadRequest))
              else if !field("decision").contains("approve") then
                ZIO.succeed(errorRedirect(pending.redirectUri, pending.state)("access_denied", "you declined"))
              else
                val code = core.signer.sign(Purpose.McpCode, McpCode(
                  pending.email, pending.clientId, pending.redirectUri, pending.codeChallenge, pending.resource, pending.scope,
                  t + CodeSeconds, Signer.randomNonce(),
                  Some(actions(pending.app).map(_._1).filter(key => field(key).contains("yes")).toSet),
                  Some(pending.app == Launcher.Name && field("location").contains("yes")),
                ))
                ZIO.logInfo("MCP client approved") @@ ZIOAspect.annotated("app", pending.app) @@ ZIOAspect.annotated("client_id", pending.clientId) as
                  Web.seeOther(Web.withQuery(pending.redirectUri, ("code" -> code) :: pending.state.map("state" -> _).toList ++ List("iss" -> issuer)))
          yield response.addCookie(Cookie.Response(ConsentCookie, "", path = Some(Path.root / "oauth"), maxAge = Some(Duration.Zero),
            isSecure = core.secureCookies, isHttpOnly = true, sameSite = Some(Cookie.SameSite.Strict)))
        case _ => ZIO.succeed(Web.page("Can't sign in", "<p>That sign-in request isn't valid. Start again from your app.</p>", Status.BadRequest))
    }

  private def errorRedirect(redirectUri: String, state: Option[String])(error: String, description: String): Response =
    Web.seeOther(Web.withQuery(redirectUri, List("error" -> error, "error_description" -> description) ++ state.map("state" -> _) ++ List("iss" -> issuer)))

  // ---- Token endpoint ----

  private def token(request: Request): UIO[Response] =
    Web.form(request).flatMap { field =>
      val issued = field("grant_type") match
        case Some("authorization_code") => exchangeCode(field)
        case Some("refresh_token")      => refresh(field)
        case _                          => ZIO.fail(("unsupported_grant_type", "use authorization_code or refresh_token"))
      issued.foldZIO(
        (error, description) =>
          ZIO.logWarning(s"MCP token refused: $description") @@ ZIOAspect.annotated("stage", "token") @@ ZIOAspect.annotated("error", error) as
            Web.cors(Web.jsonError(Status.BadRequest, error, description)),
        json => ZIO.succeed(Web.cors(Web.json(json))),
      )
    }

  private def exchangeCode(field: String => Option[String]): IO[(String, String), String] =
    for
      t       <- core.now
      raw     <- ZIO.fromOption(field("code")).orElseFail(("invalid_request", "code is required"))
      code    <- ZIO.fromEither(core.signer.verify[McpCode](Purpose.McpCode, raw)).orElseFail(("invalid_grant", "unknown code"))
      _       <- ZIO.fail(("invalid_grant", "the code expired")).when(code.expiresAt < t)
      _       <- ZIO.fail(("invalid_grant", "the code was issued to another client")).when(!field("client_id").contains(code.clientId))
      _       <- ZIO.fail(("invalid_grant", "redirect_uri doesn't match")).when(!field("redirect_uri").contains(code.redirectUri))
      _       <- ZIO.fail(("invalid_grant", "code_verifier doesn't match"))
                   .when(!field("code_verifier").exists(Signer.pkceMatches(_, code.codeChallenge)))
      _       <- ZIO.fail(("invalid_target", "resource doesn't match the code"))
                   .when(field("resource").exists(_.stripSuffix("/") != code.resource))
      fresh   <- core.firstUse(code.nonce, code.expiresAt)
      _       <- ZIO.fail(("invalid_grant", "the code was already used")).unless(fresh)
    yield issue(McpGrant(code.email, code.clientId, code.resource, code.scope, 0, code.writes, code.location), t)

  private def refresh(field: String => Option[String]): IO[(String, String), String] =
    for
      t       <- core.now
      raw     <- ZIO.fromOption(field("refresh_token")).orElseFail(("invalid_request", "refresh_token is required"))
      grant   <- ZIO.fromEither(core.signer.verify[McpGrant](Purpose.Refresh, raw)).orElseFail(("invalid_grant", "unknown refresh token"))
      _       <- ZIO.fail(("invalid_grant", "the refresh token expired")).when(grant.expiresAt < t)
      _       <- ZIO.fail(("invalid_grant", "the refresh token was issued to another client")).when(!field("client_id").contains(grant.clientId))
      app     <- ZIO.fromOption(core.appForResource(grant.resource)).orElseFail(("invalid_grant", "that app no longer serves MCP"))
      allowed <- core.allows(grant.email, app).orElseSucceed(false)
      _       <- ZIO.fail(("invalid_grant", "access was revoked")).unless(allowed)
    yield issue(grant, t)

  private def issue(grant: McpGrant, t: Long): String =
    val access  = core.signer.sign(Purpose.Access, grant.copy(expiresAt = t + AccessSeconds))
    val refresh = core.signer.sign(Purpose.Refresh, grant.copy(expiresAt = t + RefreshSeconds))
    Json.Obj(Chunk(
      Some("access_token"  -> Json.Str(access)),
      Some("token_type"    -> Json.Str("Bearer")),
      Some("expires_in"    -> Json.Num(AccessSeconds)),
      Some("refresh_token" -> Json.Str(refresh)),
      grant.scope.map(s => "scope" -> Json.Str(s)),
    ).flatten*).toJson
