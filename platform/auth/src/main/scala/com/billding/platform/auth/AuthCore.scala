package com.billding.platform.auth

import com.billding.platform.mail.{Mailer, SmtpSettings}

import zio.*

/** A members-only app the auth server may sign people in to: codes for it only ever go to its
  * exact callback URL.
  */
final case class RegisteredApp(
  name: String,
  /** Groups whose grants admit people; for an `anyoneSignedIn` app, whose grants mark people granted. */
  groups: Set[String],
  callbackUrl: String,
  /** The app's MCP URL, e.g. https://hello.family.billdingsoftware.com/mcp, when it serves MCP. */
  mcpResource: Option[String] = None,
  /** Access.SignedIn: no grant needed, the app decides. */
  anyoneSignedIn: Boolean = false,
  /** The sign-in method its sign-in page offers first. */
  preferredLogin: Option[String] = None,
  /** What people call it, e.g. "Family hello". */
  title: String = "",
  /** For a SignedIn app: what a grant adds. Empty: a grant changes nothing there. */
  grantGives: String = "",
  /** The app's say on emailing a sign-in link to (email, path in the app). See HostedApp.welcomesByEmail. */
  welcomes: (String, String) => UIO[Boolean] = (_, _) => ZIO.succeed(false),
):
  def displayName: String = if title.nonEmpty then title else name

  /** Codes only ever go to the app's own registered callback URL. */
  def allowsCallback(url: String): Boolean = url == callbackUrl

/** What the auth server and every app's gate share. One per host process. */
final class AuthCore(
  val config: AuthConfig,
  val signer: Signer,
  val grants: GrantStore,
  val identities: IdentityStore,
  val providers: List[LoginProvider],
  /** The auth server's own origin, e.g. https://auth.billdingsoftware.com. */
  val authUrl: String,
  val secureCookies: Boolean,
  apps: Map[String, RegisteredApp],
  usedCodes: Ref[Map[String, Long]],
  /** Sends sign-in links. None: email sign-in is off. */
  val mailer: Option[Mailer],
  val emailLimits: SendLimits,
):
  import AuthCore.*

  private[auth] val locations = LocationSharing(identities)

  def app(name: String): Option[RegisteredApp] = apps.get(name)

  /** A registered app's front page, from its registered callback: never an address a request supplies. */
  def frontPage(name: String): Option[String] = app(name).map(_.callbackUrl.stripSuffix(CallbackPath) + "/")

  /** The launcher at the base domain, the landing page for anyone with nowhere else to go. */
  def launcherUrl: Option[String] = frontPage(Launcher.Name)

  /** Every app behind sign-in, by name. */
  def registeredApps: List[RegisteredApp] = apps.values.toList.sortBy(_.name)

  /** The app whose MCP URL this is. A trailing slash is ignored, nothing else. */
  def appForResource(resource: String): Option[RegisteredApp] =
    apps.values.find(_.mcpResource.exists(_ == resource.stripSuffix("/")))

  /** Marks a one-time value (a code's nonce) used. False if it already was. */
  def firstUse(nonce: String, expiresAt: Long): UIO[Boolean] =
    now.flatMap(t =>
      usedCodes.modify { used =>
        val live = used.filter((_, e) => e >= t)
        if live.contains(nonce) then (false, live) else (true, live.updated(nonce, expiresAt))
      }
    )

  def provider(id: String): Option[LoginProvider] = providers.find(_.id == id)

  val now: UIO[Long] = Clock.instant.map(_.getEpochSecond)

  def isAdmin(email: String): Boolean = config.admins.contains(Grant.normalizeEmail(email))

  /** Whether `email` may use the app: an admin, or a grant of everything, the app, or one of the
    * groups let in. Who that is comes from the app's code, unless an admin has set a [[Policy]].
    */
  def allows(email: String, app: RegisteredApp): Task[Boolean] =
    if isAdmin(email) || app.name == Launcher.Name then ZIO.succeed(true)
    else
      grants.policy(app.name).map(_.getOrElse(Policy(app.anyoneSignedIn, app.groups))).flatMap { policy =>
        if policy.anyone then ZIO.succeed(true) else holds(email, app.name, policy.groups)
      }

  private def holds(email: String, app: String, groups: Set[String]): Task[Boolean] =
    val accepted = Set("all", s"app:$app") ++ groups.map(g => s"group:$g")
    grants.targetsFor(email).map(_.exists(accepted.contains))

  /** Whether `email` was granted the app itself: an admin, or a grant of everything, the app, or
    * one of its groups. Unlike [[allows]], being signed in to an `Access.SignedIn` app isn't enough.
    */
  def hasGrant(email: String, app: RegisteredApp): Task[Boolean] =
    if isAdmin(email) then ZIO.succeed(true) else holds(email, app.name, app.groups)

  /** A one-time code saying `email` signed in, for `app` only and for one of its callbacks,
    * valid for a minute.
    */
  def issueCode(email: String, app: RegisteredApp, redirectUri: String): UIO[String] =
    now.map(t => signer.sign(Purpose.Code, SignInCode(email, app.name, redirectUri, t + CodeSeconds, Signer.randomNonce())))

  /** The email a code speaks for, if it is genuine, for this app and callback, unexpired and
    * unused. Each code works once.
    */
  def redeemCode(code: String, app: RegisteredApp, callbackUrl: String): IO[String, String] =
    for
      t       <- now
      grant   <- ZIO.fromEither(signer.verify[SignInCode](Purpose.Code, code))
      _       <- ZIO.fail("the code is for another app").unless(grant.app == app.name)
      _       <- ZIO.fail("the code is for another address").unless(grant.redirectUri == callbackUrl && app.allowsCallback(callbackUrl))
      _       <- ZIO.fail("the code has expired").unless(grant.expiresAt >= t)
      fresh   <- firstUse(grant.nonce, grant.expiresAt)
      _       <- ZIO.fail("the code was already used").unless(fresh)
    yield grant.email

object AuthCore:
  val CodeSeconds: Long    = 60
  val PendingSeconds: Long = 10 * 60
  val SessionSeconds: Long = 30L * 24 * 60 * 60
  val AccessSeconds: Long  = 60 * 60
  val RefreshSeconds: Long = 30L * 24 * 60 * 60
  val EmailLinkSeconds: Long = 15 * 60

  /** Cookies on the auth server. */
  val CentralCookie = "bs_auth"
  val LoginCookie   = "bs_login"
  val ConsentCookie = "bs_mcp_consent"

  /** Cookies on each app: host-only, so no app ever sees another's. */
  val SessionCookie = "bs_session"
  val StateCookie   = "bs_state"

  /** Where an app receives its sign-in code and where it signs out. */
  val CallbackPath = "/auth/callback"
  val LogoutPath   = "/auth/logout"
  /** Sign in (again) and come back to `?return=`: for a page the service worker served from its
    * saved copy, which never meets the redirect a page load gets.
    */
  val SignInPath   = "/auth/signin"
  /** In every app: on to the central admin page (who can use what), which checks for an admin. */
  val AdminPath    = "/auth/admin"

  /** Where a members-only app serves MCP, and its protected resource metadata (RFC 9728). */
  val McpPath         = "/mcp"
  val ResourceMetaPath = "/.well-known/oauth-protected-resource"

  def make(
    config: AuthConfig,
    grants: GrantStore,
    identities: IdentityStore,
    providers: List[LoginProvider],
    authUrl: String,
    secureCookies: Boolean,
    apps: List[RegisteredApp],
    mailer: Option[Mailer] = None,
  ): UIO[AuthCore] =
    for
      used   <- Ref.make(Map.empty[String, Long])
      limits <- SendLimits.make
    yield AuthCore(config, Signer(config.signingKey), grants, identities, providers, authUrl.stripSuffix("/"), secureCookies,
      apps.map(a => a.name -> a).toMap, used, mailer, limits)
