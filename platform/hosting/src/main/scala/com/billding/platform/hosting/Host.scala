package com.billding.platform.hosting

import zio.*
import zio.http.*

/** Serves several apps from one process, choosing the app by the request's `Host` header. */
object Host:

  /** A built app: its routes, plus every hostname that reaches it. */
  final case class Mounted(name: String, hostnames: Set[String], routes: Routes[Any, Response])

  /** Builds every app, checks no two claim the same hostname, and returns the combined routes.
    * The apps' resources and background jobs live until the given Scope closes.
    */
  def build(config: HostConfig, apps: List[HostedApp], gatekeeper: Gatekeeper): ZIO[Scope, Throwable, Routes[Any, Response]] =
    for
      home <- ZIO.when(apps.exists(_.subdomain.isEmpty))(ZIO.fromEither(URL.decode(config.publicUrl("") + "/")))
      // "All apps" must win over public apps' catch-all pages as well as the sign-in gate.
      launcher = home.fold[Routes[Any, Response]](Routes.empty) { url =>
                   Routes(Method.GET / "auth" / "apps" -> handler(Response.seeOther(url)))
                 }
      // Side by side: each app's startup is mostly waiting on the database (its pool, then
      // Flyway checking its schema), so one after another kept a deploy down ~25 s longer.
      built <- ZIO.foreachPar(apps) { app =>
                 val publicUrl = config.publicUrl(app.subdomain)
                 val settings  = Settings.checked(app.name, sys.env)
                 ZIO.logInfo(s"Starting app ${app.name} at $publicUrl (${app.access})") *>
                   app.routes(AppContext(publicUrl, who => gatekeeper.hasGrant(app, who), app.name, settings))
                     .ensuring(settings.logProblems)
                     .map(app -> _)
                     .tapErrorCause(cause =>
                       ZIO.logErrorCause(s"App ${app.name} failed to start", cause)
                         @@ ZIOAspect.annotated("stage", "app-startup") @@ ZIOAspect.annotated("app", app.name)
                     )
               }.withParallelism(6)
      mcp <- ZIO.attempt(gatekeeper.mcpRoutes(config, built))
      mounted <- ZIO.foreach(built) { (app, routes) =>
                   val hostnames = app.extraHosts.map(_.toLowerCase) + config.hostname(app.subdomain).toLowerCase
                   val combined = mcp.get(app.name).fold(routes)(_ ++ routes)
                   val guarded = app.access match
                     case Access.Public => ZIO.succeed(combined)
                     case _             => ZIO.attempt(gatekeeper.protect(app, config.publicUrl(app.subdomain), combined))
                   guarded.map(r => Mounted(app.name, hostnames, launcher ++ r))
                 }
      // www.<domain> is the base domain's app under another name: send people to the one address.
      www      = home.map(_ => Mounted("www", Set(s"www.${config.baseDomain}".toLowerCase), wwwRedirect(config)))
      all      = mounted ++ www
      _       <- ZIO.fromEither(duplicateHostnames(all).toLeft(()))
                   .mapError(dupes => IllegalStateException(s"More than one app claims these hostnames: $dupes"))
    yield dispatch(all)

  private def wwwRedirect(config: HostConfig): Routes[Any, Response] =
    Routes(
      RoutePattern.any -> Handler.fromFunction[Request] { request =>
        val target = config.publicUrl("") + request.url.relative.encode
        // 302, not 301: browsers keep a 301 forever, so changing it later would need every visitor
        // to clear their cache.
        Response.status(Status.Found).addHeader(Header.Location(URL.decode(target).getOrElse(URL.root)))
      }
    )

  /** Answers on every hostname, before any app or gate: the process is up and serving. */
  val HealthPath = "/__health"

  /** Routes that hand each request to the app owning its hostname, or answer 404. */
  def dispatch(apps: List[Mounted]): Routes[Any, Response] =
    val byHost: Map[String, Handler[Any, Nothing, Request, Response]] =
      apps.flatMap { app =>
        val handler = (app.routes @@ Middleware.logAnnotate("app", app.name)).toHandler
        app.hostnames.map(_ -> handler)
      }.toMap
    Routes(
      RoutePattern.any -> Handler.fromFunctionHandler[Request] { request =>
        val hostname = hostnameOf(request)
        // The platform's health check (Fly's) uses no app's hostname: answer it here, for any host.
        if request.method == Method.GET && request.path.encode == HealthPath then Handler.succeed(Response.text("ok"))
        else
          // Only the gate may say who is signed in: drop any claim the client sent.
          byHost.getOrElse(hostname, notFound(hostname))
            .contramap[Request](SignedInUser.stripClaims)
      }
    )

  private def notFound(hostname: String): Handler[Any, Nothing, Request, Response] =
    Handler.fromZIO(
      ZIO.logWarning("No app serves this hostname") @@ ZIOAspect.annotated("hostname", hostname) as
        Response.text(s"No app is served at $hostname").status(Status.NotFound)
    )

  /** The request's hostname, lower-cased and without a port. Empty if there is no Host header. */
  def hostnameOf(request: Request): String =
    request.headers.get(Header.Host).map(_.hostAddress).getOrElse("").toLowerCase

  private def duplicateHostnames(apps: List[Mounted]): Option[String] =
    val dupes = apps
      .flatMap(app => app.hostnames.toList.map(_ -> app.name))
      .groupMap(_._1)(_._2)
      .collect { case (host, names) if names.size > 1 => s"$host (${names.mkString(", ")})" }
    Option.when(dupes.nonEmpty)(dupes.toList.sorted.mkString("; "))

  private val requestLogAnnotations =
    Middleware.logAnnotate((request: Request) =>
      Set(
        zio.LogAnnotation("method", request.method.toString),
        zio.LogAnnotation("host", hostnameOf(request)),
        zio.LogAnnotation("path", request.path.encode),
      )
    )

  /** Builds the apps and serves them until the process stops. */
  def serve(config: HostConfig, apps: List[HostedApp], gatekeeper: Gatekeeper): ZIO[Any, Throwable, Nothing] =
    ZIO.scoped {
      for
        routes  <- build(config, apps, gatekeeper)
        _       <- ZIO.logInfo(s"Serving ${apps.size} app(s) on port ${config.port} under ${config.baseDomain}")
        nothing <- Server.serve(routes @@ requestLogAnnotations)
      yield nothing
    }.provideSome[Any](Server.defaultWith(_.port(config.port).disableRequestStreaming(MaxRequestBytes)))

  /** zio-http refuses bodies over 100 KB by default, less than a 30-second recording for
    * DistributedDiscussion. Requests are still read whole into memory, so keep this modest.
    */
  val MaxRequestBytes: Int = 10 * 1024 * 1024
