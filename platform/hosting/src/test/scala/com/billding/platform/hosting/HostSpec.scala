package com.billding.platform.hosting

import zio.*
import zio.http.*
import zio.test.*

object HostSpec extends ZIOSpecDefault:

  private def app(appName: String, sub: String, extra: Set[String] = Set.empty): HostedApp =
    new HostedApp:
      val name                = appName
      val subdomain           = sub
      override val extraHosts = extra
      val access              = Access.Public
      def routes(context: AppContext) =
        ZIO.succeed(Routes(Method.GET / "whoami" -> handler(Response.text(s"$appName ${context.publicUrl}"))))

  private val local = HostConfig(port = 8080, baseDomain = "localhost")

  private def get(routes: Routes[Any, Response], host: String) =
    routes.runZIO(Request.get(URL.root / "whoami").addHeader(Header.Host(host))).flatMap(_.body.asString)

  def spec = suite("Host")(
    test("sends each request to the app whose subdomain matches, ignoring port and case") {
      for
        routes <- Host.build(local, gatekeeper = Gatekeeper.none, apps = List(app("a", "alpha"), app("b", "hello.family")))
        alpha  <- get(routes, "alpha.localhost:8080")
        family <- get(routes, "Hello.Family.LOCALHOST:8080")
      yield assertTrue(
        alpha == "a http://alpha.localhost:8080",
        family == "b http://hello.family.localhost:8080",
      )
    },
    test("answers 404 for a hostname no app serves") {
      for
        routes   <- Host.build(local, gatekeeper = Gatekeeper.none, apps = List(app("a", "alpha")))
        response <- routes.runZIO(Request.get(URL.root / "whoami").addHeader(Header.Host("nobody.localhost")))
      yield assertTrue(response.status == Status.NotFound)
    },
    test("answers the health check on any hostname, without reaching an app") {
      for
        routes  <- Host.build(local, gatekeeper = Gatekeeper.none, apps = List(app("a", "alpha")))
        unknown <- routes.runZIO(Request.get(URL.decode(Host.HealthPath).toOption.get).addHeader(Header.Host("172.19.0.2:8080")))
        none    <- routes.runZIO(Request.get(URL.decode(Host.HealthPath).toOption.get))
        body    <- unknown.body.asString
      yield assertTrue(unknown.status == Status.Ok, body == "ok", none.status == Status.Ok)
    },
    test("serves an app with no subdomain at the base domain, and redirects www there") {
      val prod = HostConfig(port = 8080, baseDomain = "example.com")
      for
        routes   <- Host.build(prod, gatekeeper = Gatekeeper.none, apps = List(app("home", ""), app("a", "alpha")))
        home     <- get(routes, "example.com")
        www      <- routes.runZIO(Request.get(URL.decode("/whoami?x=1").toOption.get).addHeader(Header.Host("www.example.com")))
      yield assertTrue(
        home == "home https://example.com",
        www.status == Status.MovedPermanently,
        www.header(Header.Location).map(_.url.encode).contains("https://example.com/whoami?x=1"),
      )
    },
    test("serves an app's extra hostnames too") {
      for
        routes <- Host.build(local, gatekeeper = Gatekeeper.none, apps = List(app("a", "alpha", extra = Set("legacy.example.com"))))
        body   <- get(routes, "legacy.example.com")
      yield assertTrue(body.startsWith("a "))
    },
    test("refuses to start when two apps claim the same hostname") {
      for exit <- Host.build(local, gatekeeper = Gatekeeper.none, apps = List(app("a", "same"), app("b", "same"))).exit
      yield assertTrue(exit.isFailure)
    },
    test("wraps members-only apps with the gatekeeper and leaves public ones alone") {
      val marking = new Gatekeeper:
        def protect(app: HostedApp, publicUrl: String, routes: Routes[Any, Response]) =
          Routes(Method.GET / "whoami" -> handler(Response.text(s"gated ${app.name} ${app.access}")))
      val members = new HostedApp:
        val name      = "fam"
        val subdomain = "fam"
        val access    = Access.Members(Set("family"))
        def routes(context: AppContext) = ZIO.succeed(Routes.empty)
      for
        routes <- Host.build(local, List(app("a", "alpha"), members), marking)
        open   <- get(routes, "alpha.localhost")
        gated  <- get(routes, "fam.localhost")
      yield assertTrue(open.startsWith("a "), gated == "gated fam Members(Set(family))")
    },
    test("refuses to start a members-only app with no gatekeeper") {
      val members = new HostedApp:
        val name      = "fam"
        val subdomain = "fam"
        val access    = Access.Members(Set("family"))
        def routes(context: AppContext) = ZIO.succeed(Routes.empty)
      for exit <- Host.build(local, List(members), Gatekeeper.none).exit
      yield assertTrue(exit.isFailure)
    },
    test("uses HTTPS without a port outside localhost") {
      assertTrue(HostConfig(8080, "billdingsoftware.com").publicUrl("openspaces") == "https://openspaces.billdingsoftware.com")
    },
    test("reports a missing or bad PORT by name") {
      assertTrue(
        HostConfig.fromEnv(Map.empty) == Left("PORT is not set"),
        HostConfig.fromEnv(Map("PORT" -> "eighty")).left.exists(_.startsWith("PORT is not a valid port")),
        HostConfig.fromEnv(Map("PORT" -> "8080")) == Right(HostConfig(8080, "localhost")),
      )
    },
  )
