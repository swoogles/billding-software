package com.billding.platform.hosting

import zio.*
import zio.http.*

/** One app served by the host, reached at `<subdomain>.<base domain>`.
  *
  * The host builds every app once at startup, inside a scope that lasts until shutdown, and sends
  * each request to the app whose subdomain matches the request's `Host` header.
  */
trait HostedApp:
  /** Short name used in logs and in grants (`app:<name>`). */
  def name: String

  /** The label(s) in front of the base domain, e.g. "openspaces" or "hello.family". Empty for the
    * base domain itself (the launcher); its www. name then redirects there.
    */
  def subdomain: String

  /** What people call the app, e.g. in the launcher's list. */
  def title: String = name

  /** One line saying what the app is for, shown under its title in the launcher. */
  def description: String = ""

  /** Whether the launcher lists it. False for an address that only forwards to another app. */
  def listed: Boolean = true

  /** For an `Access.SignedIn` app that gives grant holders more (see `SignedInUser.isGranted`):
    * what a grant gives, shown on the admin's switch for it, e.g. "Lets them start discussions".
    * Empty means a grant changes nothing here, so the admin page offers none.
    */
  def grantGives: String = ""

  /** Further full hostnames this app answers on, e.g. a legacy custom domain. */
  def extraHosts: Set[String] = Set.empty

  /** Who may use the app. No default, so every app states it. The host enforces it: a members-only
    * app's routes only ever see signed-in people with a grant for it.
    */
  def access: Access

  /** Operations exposed to agents. The host supplies an MCP server unless the app has its own. */
  def agentTools: List[AppTool] = Nil

  def agentReads: List[AppRead] = Nil

  /** MCP Apps views that `agentTools` name with `AppTool.view`. */
  def agentViews: List[AppView] = Nil

  /** Whether an app supplies its own MCP server at `/mcp`. If so, the auth server issues
    * MCP clients tokens for it, bound to it alone, and the gate checks them on every call.
    */
  def servesMcp: Boolean = false

  /** Exact paths of a members-only app that anyone may load, signed in or not, with no identity
    * (the gate strips any claim headers). For what a page outside the app needs, such as an MCP
    * view running inside an AI assistant, which has no cookie of ours. Each must be safe to
    * serve to anyone, or check something else itself (a WebSocket that wants a ticket).
    */
  def publicPaths: Set[String] = Set.empty

  /** For an `Access.SignedIn` app whose pages anyone may read: someone with no session is let
    * through as nobody (no `SignedInUser`) instead of being sent to sign in, and the app keeps its
    * actions to the signed-in, answering 401 (`Requests.me`). The page's Sign in link
    * (`/auth/signin`) signs them in and comes back. Someone signed in is recognized as usual.
    */
  def openToVisitors: Boolean = false

  /** Whether this app vouches for emailing a sign-in link to `email`, who is on the way to `path`
    * in it: one of its own people (a Secret Santa member), or someone holding a live invite link.
    * Without that, the auth server only emails links to admins, grant holders and people who have
    * signed in before, so its form can't be used to send mail to strangers. Only for email
    * sign-in; Google and GitHub are open to anyone as before. The answer never reaches the
    * browser (it gets the same reply either way).
    */
  def welcomesByEmail(email: String, path: String): UIO[Boolean] = ZIO.succeed(false)

  /** The sign-in method to offer first, e.g. "github". The others stay available. */
  def preferredLogin: Option[String] = None

  /** For an `Access.SignedIn` app: groups whose members the gate marks as granted
    * (`SignedInUser.isGranted`), as `Access.Members` apps do. The app decides what that allows,
    * such as starting something others need an invite for. Ignored for other kinds of access.
    */
  def grantGroups: Set[String] = Set.empty

  /** Acquires the app's resources and starts its background jobs, then returns its routes.
    *
    * Anything acquired here should be tied to the given Scope, which closes when the host shuts
    * down. Background fibers must not be children of the fiber running this effect, because that
    * fiber ends as soon as the routes are returned: start them with `forkScoped`.
    */
  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]]

/** Who may use an app. */
enum Access:
  /** Anyone. The app does its own sign-in, or needs none. */
  case Public

  /** Signed-in people granted this app, one of these groups, or everything. */
  case Members(groups: Set[String])

  /** Anyone signed in. The app decides what each person may do (OpenSpaces: its approval list). */
  case SignedIn

/** What the host tells an app about where it is served. */
final case class AppContext(
  /** The app's public origin, with no trailing slash, e.g. "https://openspaces.billdingsoftware.com". */
  publicUrl: String,
  /** Whether someone holds a central grant for this app (or is an admin), asked about anyone, not
    * just the person making the request. `who` is an email, or the GitHub login of someone who has
    * signed in with GitHub. False for a host without central sign-in, and when the check fails.
    */
  hasGrant: String => UIO[Boolean] = _ => ZIO.succeed(false),
  /** The app's name (`HostedApp.name`), for its log lines. */
  app: String = "app",
  /** Where the app reads its settings. The process's environment (checked for pasting mistakes
    * as each variable is first read: see [[Settings]]), except in tests.
    */
  env: Map[String, String] = sys.env,
):
  /** Served from this machine (`localhost` or `*.localhost`), as in development and tests. */
  def isLocal: Boolean =
    val host = Option(java.net.URI(publicUrl).getHost).getOrElse("")
    host == "localhost" || host.endsWith(".localhost") || host == "127.0.0.1"

  /** A setting that must read well for the app to start: a `Left` problem stops startup, logged
    * with stage `<app>-config` and the app's name, as "<app> settings: <problem>".
    */
  def setting[A](read: Either[String, A]): IO[Throwable, A] =
    ZIO.fromEither(read).mapError(problem => IllegalStateException(s"$app settings: $problem"))
      .tapError(e => ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage" -> s"$app-config", "app" -> app))

  /** Logs a warning at startup with the app's config stage, e.g. a feature that's off. */
  def warn(message: String): UIO[Unit] =
    ZIO.logWarning(message) @@ ZIOAspect.annotated("stage" -> s"$app-config", "app" -> app)

/** Puts non-public apps behind sign-in. The host wraps every such app's routes with it. */
trait Gatekeeper:
  /** Additional routes installed inside the normal gate, after every app is built. */
  def mcpRoutes(config: HostConfig, apps: List[(HostedApp, Routes[Any, Response])]): Map[String, Routes[Any, Response]] = Map.empty

  def protect(app: HostedApp, publicUrl: String, routes: Routes[Any, Response]): Routes[Any, Response]

  /** See [[AppContext.hasGrant]]. */
  def hasGrant(app: HostedApp, who: String): UIO[Boolean] = ZIO.succeed(false)

object Gatekeeper:
  /** For hosts with only public apps (and tests): refuses to serve any other app at all. */
  val none: Gatekeeper = new Gatekeeper:
    def protect(app: HostedApp, publicUrl: String, routes: Routes[Any, Response]) =
      throw IllegalStateException(s"App ${app.name} needs sign-in, but this host has none")
