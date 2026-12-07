package com.billding.platform.auth

import com.billding.platform.hosting.*
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import TestBrowser.*

/** MCP clients get tokens through the auth server, each bound to one app's MCP server. A fake
  * browser does the person's part (sign-in, consent) and the test does the client's part.
  */
object McpAuthSpec extends ZIOSpecDefault:

  private val host = HostConfig(port = 8080, baseDomain = "localhost")

  /** A members-only app whose "MCP server" answers with who the gate says is calling. */
  private def mcpApp(appName: String, sub: String, groups: Set[String]): HostedApp =
    new HostedApp:
      val name               = appName
      val subdomain          = sub
      val access             = Access.Members(groups)
      override val servesMcp = true
      def routes(context: AppContext) =
        ZIO.succeed(Routes(
          Method.POST / "mcp" -> handler((r: Request) => Response.text(s"$appName mcp for ${SignedInUser.email(r).getOrElse("nobody")}")),
          Method.GET / ""     -> handler((r: Request) => Response.text("page")),
        ))

  private val family = mcpApp("familyhello", "hello.family", Set("family"))
  private val club   = mcpApp("club", "club", Set.empty)

  private val Auth        = "http://auth.localhost:8080"
  private val FamilyMcp   = "http://hello.family.localhost:8080/mcp"
  private val ClubMcp     = "http://club.localhost:8080/mcp"
  private val ClientBack  = "http://127.0.0.1:9999/callback"
  private val Verifier    = "v" * 50

  private val config = AuthConfig(Array.fill(32)(7.toByte), Set("bill@example.com"), None, None, devLogin = true)

  private def world(grants: Map[String, Set[String]]) =
    for
      store   <- GrantStore.inMemory(grants)
      ids     <- IdentityStore.inMemory()
      client  <- Client.default.build.map(_.get[Client])
      core    <- CentralAuth.make(host, config, store, ids, client, List(family, club))
      clients <- CentralAuth.clients(core, client)
      routes  <- Host.build(host, List(AuthApp(core, clients), family, club), AuthGate(core))
    yield (routes, store)

  private def field(json: String, name: String): Option[String] =
    json.fromJson[Json.Obj].toOption.flatMap(_.get(name)).flatMap(_.asString)

  private val RequestField = """name="request" value="([^"]+)"""".r
  private val PendingField = """name="pending" value="([^"]+)"""".r

  /** The client registers (DCR). */
  private def register(b: Browser) =
    b.send(Request.post(URL.decode(s"$Auth/oauth/register").toOption.get,
      Body.fromString(s"""{"redirect_uris":["$ClientBack"],"client_name":"Test assistant"}""")))
      .flatMap(text).map(field(_, "client_id").get)

  private def authorizeUrl(clientId: String, resource: String, redirect: String = ClientBack) =
    s"$Auth/oauth/authorize?response_type=code&client_id=${Web.encode(clientId)}&redirect_uri=${Web.encode(redirect)}" +
      s"&code_challenge=${Signer.pkceChallenge(Verifier)}&code_challenge_method=S256&resource=${Web.encode(resource)}&state=st"

  /** The person's part: sign in on the auth server as `email` if needed, see the consent page. */
  private def toConsent(b: Browser, clientId: String, resource: String, email: String) =
    for
      first   <- b.get(authorizeUrl(clientId, resource))
      page    <- text(first)
      consent <- PendingField.findFirstMatchIn(page) match
                   case None => ZIO.succeed(first) // already signed in: this is the consent page (or a refusal)
                   case Some(m) =>
                     // Signed in, the auth server resumes the authorization: one more hop, which
                     // is the consent page or a redirect to the client (not followed: the client gets it).
                     b.postForm(s"$Auth/dev-login", "email" -> email, "pending" -> m.group(1))
                       .flatMap(r => b.get(java.net.URI(Auth + "/").resolve(location(r).get).toString))
    yield consent

  /** Sign-in and consent, then the code: the redirect the client receives. */
  private def approve(b: Browser, clientId: String, resource: String, email: String) =
    for
      consent  <- toConsent(b, clientId, resource, email)
      request  <- text(consent).map(RequestField.findFirstMatchIn(_).map(_.group(1)).get)
      approved <- b.postForm(s"$Auth/oauth/authorize", "request" -> request, "decision" -> "approve")
    yield location(approved).get

  private def query(url: String, name: String) =
    URL.decode(url).toOption.flatMap(_.queryParams.queryParam(name))

  private def tokenRequest(b: Browser, fields: (String, String)*) =
    b.postForm(s"$Auth/oauth/token", fields*).flatMap(r => text(r).map(r.status -> _))

  private def exchange(b: Browser, clientId: String, code: String, resource: String) =
    tokenRequest(b, "grant_type" -> "authorization_code", "code" -> code, "client_id" -> clientId,
      "redirect_uri" -> ClientBack, "code_verifier" -> Verifier, "resource" -> resource)

  /** A whole client sign-in: returns (access token, refresh token). */
  private def tokens(b: Browser, email: String, resource: String) =
    for
      clientId   <- register(b)
      back       <- approve(b, clientId, resource, email)
      (_, json)  <- exchange(b, clientId, query(back, "code").get, resource)
    yield (clientId, field(json, "access_token").get, field(json, "refresh_token").get)

  private def callMcp(b: Browser, url: String, token: Option[String]) =
    b.send(token.foldLeft(Request.post(URL.decode(url).toOption.get, Body.fromString("{}")))((r, t) => r.addHeader(Header.Authorization.Bearer(t))))

  def spec = suite("MCP tokens")(
    test("an app's MCP server says where to get tokens, and an unauthenticated call is pointed there") {
      for
        (routes, _) <- world(Map.empty)
        b           <- browser(routes)
        call        <- callMcp(b, FamilyMcp, None)
        metaUrl      = call.headers.get("WWW-Authenticate").flatMap("""resource_metadata="([^"]+)"""".r.findFirstMatchIn(_)).map(_.group(1))
        meta        <- b.get(metaUrl.get).flatMap(text)
        asMeta      <- b.get(s"$Auth/.well-known/oauth-authorization-server").flatMap(text)
      yield assertTrue(
        call.status == Status.Unauthorized,
        metaUrl.contains("http://hello.family.localhost:8080/.well-known/oauth-protected-resource/mcp"),
        field(meta, "resource").contains(FamilyMcp),
        meta.contains(Auth),
        field(asMeta, "token_endpoint").contains(s"$Auth/oauth/token"),
      )
    },
    test("a family member's assistant gets a token for the family app's MCP and is seen as her") {
      for
        (routes, _)      <- world(Map("wife@example.com" -> Set("group:family")))
        b                <- browser(routes)
        (_, access, _)   <- tokens(b, "wife@example.com", FamilyMcp)
        answer           <- callMcp(b, FamilyMcp, Some(access)).flatMap(text)
      yield assertTrue(answer == "familyhello mcp for wife@example.com")
    },
    test("a token for one app's MCP is refused by another app's, even for someone allowed in both") {
      for
        (routes, _)      <- world(Map("bill@example.com" -> Set.empty))
        b                <- browser(routes)
        (_, access, _)   <- tokens(b, "bill@example.com", FamilyMcp)
        club             <- callMcp(b, ClubMcp, Some(access))
      yield assertTrue(club.status == Status.Unauthorized, club.headers.get("WWW-Authenticate").exists(_.contains("another app")))
    },
    test("someone without a grant for the app gets no code at all") {
      for
        (routes, _) <- world(Map("attendee@example.com" -> Set("app:openspaces")))
        b           <- browser(routes)
        clientId    <- register(b)
        refused     <- toConsent(b, clientId, FamilyMcp, "attendee@example.com")
        back         = location(refused).getOrElse("")
      yield assertTrue(back.startsWith(ClientBack), query(back, "error").contains("access_denied"), query(back, "code").isEmpty)
    },
    test("revoking the grant stops MCP calls and refreshes at once") {
      for
        (routes, store)            <- world(Map("wife@example.com" -> Set("group:family")))
        b                          <- browser(routes)
        (clientId, access, refresh) <- tokens(b, "wife@example.com", FamilyMcp)
        _                          <- store.remove("wife@example.com", "group:family")
        call                       <- callMcp(b, FamilyMcp, Some(access))
        (status, json)             <- tokenRequest(b, "grant_type" -> "refresh_token", "refresh_token" -> refresh, "client_id" -> clientId)
      yield assertTrue(call.status == Status.Forbidden, status == Status.BadRequest, field(json, "error").contains("invalid_grant"))
    },
    test("a refresh gives a new working token for the same app") {
      for
        (routes, _)                 <- world(Map("wife@example.com" -> Set("group:family")))
        b                           <- browser(routes)
        (clientId, _, refresh)      <- tokens(b, "wife@example.com", FamilyMcp)
        (status, json)              <- tokenRequest(b, "grant_type" -> "refresh_token", "refresh_token" -> refresh, "client_id" -> clientId)
        answer                      <- callMcp(b, FamilyMcp, field(json, "access_token")).flatMap(text)
      yield assertTrue(status == Status.Ok, answer == "familyhello mcp for wife@example.com")
    },
    test("a code works once, and only with the right PKCE verifier") {
      for
        (routes, _)  <- world(Map("wife@example.com" -> Set("group:family")))
        b            <- browser(routes)
        clientId     <- register(b)
        back         <- approve(b, clientId, FamilyMcp, "wife@example.com")
        code          = query(back, "code").get
        (wrong, _)   <- tokenRequest(b, "grant_type" -> "authorization_code", "code" -> code, "client_id" -> clientId,
                          "redirect_uri" -> ClientBack, "code_verifier" -> ("w" * 50))
        (first, _)   <- exchange(b, clientId, code, FamilyMcp)
        (again, j)   <- exchange(b, clientId, code, FamilyMcp)
      yield assertTrue(wrong == Status.BadRequest, first == Status.Ok, again == Status.BadRequest, j.contains("already used"))
    },
    test("the browser's app cookie is no substitute for a bearer token at /mcp") {
      for
        (routes, _) <- world(Map("wife@example.com" -> Set("group:family")))
        b           <- browser(routes)
        (page, _)   <- b.browse("http://hello.family.localhost:8080/")
        pending     <- text(page).map(PendingField.findFirstMatchIn(_).map(_.group(1)).get)
        after       <- b.postForm(s"$Auth/dev-login", "email" -> "wife@example.com", "pending" -> pending)
        (app, _)    <- b.browse(location(after).get)
        call        <- callMcp(b, FamilyMcp, None)
      yield assertTrue(app.status == Status.Ok, call.status == Status.Unauthorized)
    },
    test("codes never go to an unregistered return address, or for a resource no app serves") {
      for
        (routes, _) <- world(Map("wife@example.com" -> Set("group:family")))
        b           <- browser(routes)
        clientId    <- register(b)
        badReturn   <- b.get(authorizeUrl(clientId, FamilyMcp, redirect = "https://evil.example/cb"))
        badResource <- b.get(authorizeUrl(clientId, "http://hello.family.localhost:8080/other"))
      yield assertTrue(
        badReturn.status == Status.BadRequest,                                 // an error page, no redirect
        location(badResource).flatMap(query(_, "error")).contains("invalid_target"),
      )
    },
    test("only the browser that was shown the consent page can approve it") {
      for
        (routes, _) <- world(Map("wife@example.com" -> Set("group:family")))
        wife        <- browser(routes)
        clientId    <- register(wife)
        consent     <- toConsent(wife, clientId, FamilyMcp, "wife@example.com")
        request     <- text(consent).map(RequestField.findFirstMatchIn(_).map(_.group(1)).get)
        other       <- browser(routes)
        forged      <- other.postForm(s"$Auth/oauth/authorize", "request" -> request, "decision" -> "approve")
      yield assertTrue(forged.status == Status.BadRequest, location(forged).isEmpty)
    },
  )
