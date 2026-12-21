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

  private val nativeApp = new HostedApp:
    val name = "conference"
    val subdomain = "conference"
    val access = Access.SignedIn
    override val servesMcp = true
    override val agentViews = List(AppView("schedule", "Conference", _ => "", Set("schedule"), List("schedule_state")))
    override val agentReads = List(AppRead.native("schedule", "Conference schedule."))
    def routes(context: AppContext) = ZIO.succeed(Routes(
      Method.POST / "mcp" -> handler((r: Request) =>
        if SignedInUser.email(r).contains("ana@example.com") && r.headers.get("Authorization").isEmpty &&
            r.headers.get("Cookie").isEmpty && !SignedInUser.isGranted(r) then
          Response.json("""{"result":{"structuredContent":{"topic":"Lunch"}}}""")
        else Response.status(Status.Forbidden)
      ),
    ))

  private val help = new HostedApp:
    val name = "help"
    val subdomain = "help"
    val access = Access.Members(Set("family"))
    override val agentTools = List(AppTool("record_check_in", "Save", writes = true) { (c, _) =>
      c.request(Request.post(URL.root / "save", Body.empty))
    })
    def routes(context: AppContext) = ZIO.succeed(Routes(Method.POST / "save" -> handler((r: Request) =>
      Response.json(SignedInUser.email(r).toJson))))

  private val notes = new HostedApp:
    val name = "notes"
    val subdomain = "notes"
    val access = Access.Members(Set("family"))
    override val agentReads = List(
      AppRead.get("mine", "My notes.", "/api/mine"),
      AppRead.byId("get_note", "A note by id.")(id => s"/api/mine/$id"),
    )
    def routes(context: AppContext) = ZIO.succeed(Routes(
      Method.GET / "api" / "mine" -> handler((r: Request) => Response.json(SignedInUser.email(r).toJson)),
      Method.GET / "api" / "mine" / string("id") -> handler((id: String, _: Request) => Response.json(id.toJson)),
    ))

  private val bus = new HostedApp:
    val name = "bus"
    val subdomain = "bus"
    val access = Access.Public
    override val agentReads = List(AppRead.data("timetable", "Scheduled buses.")("Bus times"))
    def routes(context: AppContext) = ZIO.succeed(Routes(Method.GET / trailing -> handler(Response.text("page"))))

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
      apps     = List(family, club, notes, bus, nativeApp, help)
      core    <- CentralAuth.make(host, config, store, ids, client, apps :+ Launcher.registration)
      clients <- CentralAuth.clients(core, client)
      routes  <- Host.build(host, AuthApp(core, clients) :: Launcher(core, host, apps) :: apps, AuthGate(core))
    yield (routes, store)

  private def field(json: String, name: String): Option[String] =
    json.fromJson[Json.Obj].toOption.flatMap(_.get(name)).flatMap(_.asString)

  private val RequestField = """name="request" value="([^"]+)"""".r
  private val PendingField = """name="pending" value="([^"]+)"""".r

  /** The client registers (DCR). */
  private def register(b: Browser, callback: String = ClientBack) =
    b.send(Request.post(URL.decode(s"$Auth/oauth/register").toOption.get,
      Body.fromString(s"""{"redirect_uris":["$callback"],"client_name":"Test assistant"}""")))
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
  private def approve(b: Browser, clientId: String, resource: String, email: String, write: String = "no", locationAccess: String = "no") =
    for
      consent  <- toConsent(b, clientId, resource, email)
      request  <- text(consent).map(RequestField.findFirstMatchIn(_).map(_.group(1)).get)
      approved <- b.postForm(s"$Auth/oauth/authorize", "request" -> request, "decision" -> "approve", "help_record_check_in" -> write, "location" -> locationAccess)
    yield location(approved).get

  private def query(url: String, name: String) =
    URL.decode(url).toOption.flatMap(_.queryParams.queryParam(name))

  private def tokenRequest(b: Browser, fields: (String, String)*) =
    b.postForm(s"$Auth/oauth/token", fields*).flatMap(r => text(r).map(r.status -> _))

  private def exchange(b: Browser, clientId: String, code: String, resource: String) =
    tokenRequest(b, "grant_type" -> "authorization_code", "code" -> code, "client_id" -> clientId,
      "redirect_uri" -> ClientBack, "code_verifier" -> Verifier, "resource" -> resource)

  /** A whole client sign-in: returns (access token, refresh token). */
  private def tokens(b: Browser, email: String, resource: String, write: String = "no", locationAccess: String = "no") =
    for
      clientId   <- register(b)
      back       <- approve(b, clientId, resource, email, write, locationAccess)
      (_, json)  <- exchange(b, clientId, query(back, "code").get, resource)
    yield (clientId, field(json, "access_token").get, field(json, "refresh_token").get)

  private def callMcp(b: Browser, url: String, token: Option[String]) =
    b.send(token.foldLeft(Request.post(URL.decode(url).toOption.get, Body.fromString("{}")))((r, t) => r.addHeader(Header.Authorization.Bearer(t))))

  private val root = "http://localhost:8080/mcp"
  private val privateUrl = "http://notes.localhost:8080/mcp"
  private val publicUrl = "http://bus.localhost:8080/mcp"

  private def rpc(b: Browser, url: String, token: Option[String], method: String, params: String = "{}") =
    val request = Request.post(URL.decode(url).toOption.get,
      Body.fromString(s"""{"jsonrpc":"2.0","id":1,"method":"$method","params":$params}"""))
      .addHeader(Header.ContentType(MediaType.application.json))
      .addHeader(Header.Accept(MediaType.application.json, MediaType.text.`event-stream`))
      .addHeader("MCP-Protocol-Version", "2025-11-25")
    b.send(token.foldLeft(request)((r, t) => r.addHeader(Header.Authorization.Bearer(t)))).flatMap(text)

  def spec = suite("MCP tokens")(
    test("a public app serves MCP alongside its page without a token") {
      for
        (routes, _) <- world(Map.empty)
        b <- browser(routes)
        listed <- rpc(b, publicUrl, None, "tools/list")
        answer <- rpc(b, publicUrl, None, "tools/call", """{"name":"timetable","arguments":{}}""")
        invalid <- b.send(Request.post(URL.decode(publicUrl).toOption.get, Body.empty).addHeader("Origin", "https://other.example"))
      yield assertTrue(listed.contains("timetable"), answer.contains("Bus times"), invalid.status == Status.Forbidden)
    },
    test("location needs a signed-in browser, explicit root client consent and a fresh fix in the same account") {
      val base = "http://localhost:8080"
      val email = "ana@example.com"
      val read = """{"name":"get_my_location","arguments":{}}"""
      def save(b: Browser, version: String, action: String, point: String, origin: String = base) =
        b.send(Request.post(URL.decode(s"$base/api/location/$action").toOption.get, Body.fromString(point))
          .addHeader("Origin", origin).addHeader("X-Location-Version", version))
      for
        (routes, _) <- world(Map.empty)
        b <- browser(routes)
        other <- browser(routes)
        anon <- save(other, "fake", "start", "{}")
        (_, regular, _) <- tokens(b, email, root)
        (client, approved, refresh) <- tokens(b, email, root, locationAccess = "yes")
        (_, bob, _) <- tokens(other, "bob@example.com", root, locationAccess = "yes")
        page <- b.browse(base + "/auth/location").flatMap(pair => text(pair._1))
        version = """data-version="([^"]+)"""".r.findFirstMatchIn(page).get.group(1)
        clearKey = """data-clear="([^"]+)"""".r.findFirstMatchIn(page).get.group(1)
        now <- Clock.instant.map(_.getEpochSecond)
        point = s"""{"latitude":38.5,"longitude":-106.9,"accuracy":8,"captured":$now}"""
        foreign <- save(b, version, "once", point, "https://other.example")
        bad <- save(b, version, "start", point.replace("38.5", "138.5"))
        stale <- save(b, version, "once", point.replace(now.toString, (now - 120).toString))
        started <- save(b, version, "start", point).flatMap(text)
        session = field(started, "version").get
        hidden <- rpc(b, root, Some(regular), "tools/list")
        denied <- rpc(b, root, Some(regular), "tools/call", read)
        listed <- rpc(b, root, Some(approved), "tools/list")
        found <- rpc(b, root, Some(approved), "tools/call", read)
        missing <- rpc(other, root, Some(bob), "tools/call", read)
        updated <- save(b, session, "update", point.replace("38.5", "38.6"))
        (_, refreshed) <- tokenRequest(b, "client_id" -> client, "grant_type" -> "refresh_token", "refresh_token" -> refresh)
        current <- rpc(b, root, field(refreshed, "access_token"), "tools/call", read)
        cleared <- save(b, clearKey, "clear", "{}").flatMap(text)
        replay <- save(b, session, "update", point)
        gone <- rpc(b, root, Some(approved), "tools/call", read)
        once <- save(b, field(cleared, "version").get, "once", point).flatMap(text)
        cannotRepeat <- save(b, field(once, "version").get, "update", point)
        _ <- TestClock.adjust(601.seconds)
        expired <- rpc(b, root, Some(approved), "tools/call", read)
      yield assertTrue(anon.status == Status.Unauthorized, foreign.status == Status.Forbidden,
        bad.status == Status.BadRequest, stale.status == Status.BadRequest,
        !hidden.contains("get_my_location"), denied.contains("unavailable"), listed.contains("get_my_location"),
        found.contains("38.5"), missing.contains("No recent fix for b…@example.com"),
        !missing.contains("bob@example.com"), !missing.contains("38.5"), updated.status == Status.Ok,
        current.contains("38.6"), !current.contains("38.5"), gone.contains("No recent fix"),
        replay.status == Status.Conflict, cannotRepeat.status == Status.Conflict, expired.contains("No recent fix"))
    },
    test("ongoing sharing is device-specific, requires confirmation and survives the hourly cutoff until cleared") {
      val base = "http://localhost:8080"
      val bus = "http://bus.localhost:8080"
      def check(b: Browser, origin: String = bus) =
        b.send(Request.get(URL.decode(s"$base/api/location/device").toOption.get).addHeader("Origin", origin))
      def upload(b: Browser, key: String, action: String, origin: String, confirm: Boolean = false) =
        Clock.instant.flatMap { time =>
          val point = s"""{"latitude":38.5,"longitude":-106.9,"accuracy":8,"captured":${time.getEpochSecond},"version":"$key"}"""
          b.send(Request.post(URL.decode(s"$base/api/location/$action").toOption.get, Body.fromString(point))
            .addHeader("Origin", origin).addHeader("X-Location-Version", key)
            .addHeader("X-Confirm-Continuous", if confirm then "yes" else "no"))
        }
      val email = "ana@example.com"
      val read = """{"name":"get_my_location","arguments":{}}"""
      for
        (routes, _) <- world(Map.empty)
        b <- browser(routes)
        other <- browser(routes)
        _ <- tokens(b, email, root)
        _ <- tokens(other, email, root)
        page <- b.browse(base + "/auth/location").flatMap(pair => text(pair._1))
        version = """data-version="([^"]+)"""".r.findFirstMatchIn(page).get.group(1)
        off <- check(b)
        no <- upload(b, version, "always", base)
        busDenied <- upload(b, version, "always", bus, true)
        enabled <- upload(b, version, "always", base, true)
        _ <- TestClock.adjust(3700.seconds)
        (_, token, _) <- tokens(b, email, root, locationAccess = "yes")
        stale <- rpc(b, root, Some(token), "tools/call", read)
        checkResp <- check(b)
        busStatus <- text(checkResp)
        key = field(busStatus, "version").get
        controls <- check(b, base).flatMap(text)
        saved <- upload(b, key, "refresh", bus)
        recent <- rpc(b, root, Some(token), "tools/call", read)
        foreign <- check(b, "https://untrusted.example")
        otherPage <- other.browse(base + "/auth/location").flatMap(pair => text(pair._1))
        wrongDevice <- check(other)
        otherUpload <- upload(other, key, "refresh", bus)
        clear = """data-clear="([^"]+)"""".r.findFirstMatchIn(otherPage).get.group(1)
        cleared <- upload(other, clear, "clear", base)
        blocked <- upload(b, key, "refresh", bus)
        gone <- rpc(b, root, Some(token), "tools/call", read)
      yield assertTrue(off.status == Status.Forbidden, no.status == Status.Forbidden, busDenied.status == Status.Forbidden,
        enabled.status == Status.Ok, stale.contains("No recent fix"), saved.status == Status.Ok, recent.contains("38.5"),
        checkResp.headers.get("Access-Control-Allow-Origin").contains(bus), !busStatus.contains("clearKey"),
        controls.contains("clearKey"),
        foreign.status == Status.Forbidden, wrongDevice.status == Status.Forbidden, otherUpload.status == Status.Forbidden,
        cleared.status == Status.Ok, blocked.status == Status.Forbidden, gone.contains("No recent fix"))
    },
    test("writes require fresh explicit consent, remain scoped to the app and follow grant revocation") {
      val email = "ana@example.com"
      val directUrl = "http://help.localhost:8080/mcp"
      val args = """{"name":"help_record_check_in","arguments":{}}"""
      for
        (routes, store) <- world(Map(email -> Set("group:family")))
        b <- browser(routes)
        (_, read, _) <- tokens(b, email, root)
        (client, write, refresh) <- tokens(b, email, root, "yes")
        (_, direct, _) <- tokens(b, email, directUrl, "yes")
        hidden <- rpc(b, root, Some(read), "tools/list")
        blocked <- rpc(b, root, Some(read), "tools/call", args)
        listed <- rpc(b, root, Some(write), "tools/list")
        saved <- rpc(b, root, Some(write), "tools/call", args)
        local <- rpc(b, directUrl, Some(direct), "tools/call", args.replace("help_", ""))
        (_, refreshed) <- tokenRequest(b, "client_id" -> client, "grant_type" -> "refresh_token", "refresh_token" -> refresh)
        renewed <- rpc(b, root, field(refreshed, "access_token"), "tools/call", args)
        _ <- store.remove(email, "group:family")
        revoked <- rpc(b, root, Some(write), "tools/call", args)
      yield assertTrue(!hidden.contains("record_check_in"), blocked.contains("unavailable"),
        listed.contains("help_record_check_in"), saved.contains(email), local.contains(email),
        renewed.contains(email), revoked.contains("unavailable"))
    },
    test("root reads on native MCP preserve approval checks, with no token, cookie or inherited grant") {
      val schedule = """{"name":"read_app","arguments":{"app":"conference","tool":"schedule"}}"""
      for
        (routes, _) <- world(Map("ana@example.com" -> Set("app:launcher")))
        ana <- browser(routes)
        bob <- browser(routes)
        (_, a, _) <- tokens(ana, "ana@example.com", root)
        (_, b, _) <- tokens(bob, "bob@example.com", root)
        (yes, no) <- rpc(ana, root, Some(a), "tools/call", schedule).zipPar(rpc(bob, root, Some(b), "tools/call", schedule))
        alias = """{"name":"conference_schedule","arguments":{}}"""
        approved <- rpc(ana, root, Some(a), "tools/call", alias)
        refused <- rpc(bob, root, Some(b), "tools/call", alias)
        helper = """{"name":"conference_schedule_state","arguments":{}}"""
        state <- rpc(ana, root, Some(a), "tools/call", helper)
        denied <- rpc(bob, root, Some(b), "tools/call", helper)
        hidden <- rpc(ana, root, Some(a), "tools/call", schedule.replace("schedule", "schedule_state"))
        listed <- rpc(ana, root, Some(a), "tools/list")
        write <- rpc(ana, root, Some(a), "tools/call", schedule.replace("schedule", "schedule_topic"))
      yield assertTrue(state.contains("structuredContent"), state.contains("Lunch"), denied.contains("403"),
        hidden.contains("unavailable"), listed.contains("ui://conference/schedule"), listed.contains(""""visibility":["app"]"""),
        yes.contains("Lunch"), approved.contains("Lunch"), refused.contains("403"), no.contains("403"), write.contains("unavailable"))
    },
    test("the root and direct servers enforce audience, tool allowlists, identity and revocation") {
      val mine = """{"name":"read_app","arguments":{"app":"notes","tool":"mine"}}"""
      val list = """{"name":"list_apps","arguments":{}}"""
      for
        (routes, store) <- world(Map("ana@example.com" -> Set("group:family")))
        b <- browser(routes)
        consent <- register(b).flatMap(id => toConsent(b, id, root, "ana@example.com")).flatMap(text)
        (_, token, _) <- tokens(b, "ana@example.com", root)
        (_, direct, _) <- tokens(b, "ana@example.com", privateUrl)
        alias = """{"name":"notes_get_note","arguments":{"id":"note-123"}}"""
        tools <- rpc(b, root, Some(token), "tools/list")
        found <- rpc(b, root, Some(token), "tools/call", alias)
        invalid <- rpc(b, root, Some(token), "tools/call", alias.replace("note-123", "../mine"))
        wrongType <- rpc(b, root, Some(token), "tools/call", alias.replace("\"note-123\"", "123"))
        extra <- rpc(b, root, Some(token), "tools/call", alias.replace("notes_get_note", "notes_mine"))
        index <- rpc(b, root, Some(token), "tools/call", list)
        read <- rpc(b, root, Some(token), "tools/call", mine)
        note <- rpc(b, privateUrl, Some(direct), "tools/call", """{"name":"get_note","arguments":{"id":"note-123"}}""")
        badId <- rpc(b, privateUrl, Some(direct), "tools/call", """{"name":"get_note","arguments":{"id":"../mine"}}""")
        unknown <- rpc(b, root, Some(token), "tools/call", mine.replace("mine", "delete"))
        cross <- callMcp(b, privateUrl, Some(token))
        reverse <- callMcp(b, root, Some(direct))
        _ <- store.remove("ana@example.com", "group:family")
        remaining <- rpc(b, root, Some(token), "tools/list")
        cached <- rpc(b, root, Some(token), "tools/call", alias)
        after <- rpc(b, root, Some(token), "tools/call", list)
        denied <- rpc(b, root, Some(token), "tools/call", mine)
      yield assertTrue(consent.contains("across the apps"), consent.contains("""name="list_add_items""""),
        consent.contains("Add to family lists (optional)"), !consent.contains(" checked"), index.contains(privateUrl), index.contains(publicUrl),
        tools.contains("notes_get_note"), index.contains("notes_get_note"), found.contains("note-123"),
        invalid.contains("valid id"), wrongType.contains("isError"), extra.contains("Unexpected argument"),
        !remaining.contains("notes_get_note"), cached.contains("unavailable"),
        !index.contains(ClubMcp), read.contains("ana@example.com"), note.contains("note-123"),
        badId.contains("valid id"), unknown.contains("unavailable"), cross.status == Status.Unauthorized,
        reverse.status == Status.Unauthorized, !after.contains(privateUrl), denied.contains("unavailable"))
    },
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
    test("a native client can choose a loopback port but must redeem on that exact callback") {
      for
        (routes, _) <- world(Map("wife@example.com" -> Set("group:family")))
        b           <- browser(routes)
        clientId    <- register(b, "http://127.0.0.1/callback")
        back        <- approve(b, clientId, FamilyMcp, "wife@example.com")
        code         = query(back, "code").get
        (wrong, _)  <- tokenRequest(b, "grant_type" -> "authorization_code", "code" -> code, "client_id" -> clientId,
                         "redirect_uri" -> "http://127.0.0.1:1234/callback", "code_verifier" -> Verifier)
        (valid, _)  <- exchange(b, clientId, code, FamilyMcp)
      yield assertTrue(back.startsWith(ClientBack + "?"), wrong == Status.BadRequest, valid == Status.Ok)
    },
    test("only the port of a portless HTTP loopback registration may vary") {
      val client = KnownClient("id", "native", List("http://127.0.0.1/callback", "http://[::1]/cb",
        "https://example.com/cb", "http://localhost:1234/cb"))
      val invalid = List("http://localhost:60574/callback", "http://127.0.0.1:60574/other",
        "http://127.0.0.1:60574/callback?extra", "http://127.0.0.1:60574@evil.example/callback",
        "http://127.0.0.1:65536/callback", "http://127.0.0.1:0/callback",
        "https://example.com:60574/cb", "http://localhost:60574/cb")
      assertTrue(client.allowsRedirect("http://127.0.0.1:60574/callback"),
        client.allowsRedirect("http://[::1]:60574/cb"), !invalid.exists(client.allowsRedirect))
    },
    test("Claude Code is pinned, since Cloudflare blocks fetching its metadata from Fly") {
      val claudeCode = ClientResolver.pinned.get("https://claude.ai/oauth/claude-code-client-metadata")
      assertTrue(claudeCode.exists(_.allowsRedirect("http://localhost:57209/callback")),
        claudeCode.exists(_.allowsRedirect("http://127.0.0.1:57209/callback")),
        !claudeCode.exists(_.allowsRedirect("http://localhost:57209/other")))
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
