package com.billding.platform.auth

import com.billding.platform.db.{Database, DbSettings}
import com.billding.platform.hosting.{Access, HostConfig, HostedApp}
import zio.*
import zio.http.*

/** Everything a host needs for central sign-in: the auth server app, the launcher at the base
  * domain, and the gate for members-only apps.
  */
final case class CentralAuth(app: AuthApp, launcher: Launcher, gate: AuthGate, core: AuthCore)

object CentralAuth:
  val Subdomain = "auth"

  /** Builds central sign-in for `apps` from the environment. Fails at startup, naming each bad
    * variable, rather than serving a half-working sign-in.
    */
  def fromEnv(host: HostConfig, env: Map[String, String], apps: List[HostedApp]): ZIO[Scope, Throwable, CentralAuth] =
    for
      config   <- ZIO.fromEither(AuthConfig.fromEnv(env, host.isLocal))
                    .tapError(problems => ZIO.foreachDiscard(problems)(p => ZIO.logError(p) @@ ZIOAspect.annotated("stage", "auth-config")))
                    .mapError(problems => IllegalStateException(s"Auth configuration: ${problems.mkString("; ")}"))
      settings <- ZIO.fromEither(DbSettings.fromEnv(env))
                    .tapError(problem => ZIO.logError(problem) @@ ZIOAspect.annotated("stage", "db-config"))
                    .mapError(IllegalStateException(_))
      pool     <- Database.pool(settings)
      _        <- Database.migrate(pool, "auth")
      client   <- Client.default.build.map(_.get[Client])
      core     <- make(host, config, GrantStore.Postgres(pool), IdentityStore.Postgres(pool), client, apps :+ Launcher.registration)
      clients  <- clients(core, client)
    yield CentralAuth(AuthApp(core, clients), Launcher(core, host, apps), AuthGate(core), core)

  /** Central sign-in with the given grants: also what tests use, with their own `mailer`. */
  def make(
    host: HostConfig,
    config: AuthConfig,
    grants: GrantStore,
    identities: IdentityStore,
    client: Client,
    apps: List[HostedApp],
    mailer: Option[Mailer] = None,
  ): UIO[AuthCore] =
    // Locally without SMTP, sign-in links go to the log, so email sign-in can still be tried.
    val sender = mailer.orElse(config.smtp.map(Mailer.Smtp(_))).orElse(Option.when(config.devLogin)(Mailer.Log))
    val providers =
      config.google.map(LoginProvider.Google(_, client)).toList ++
        config.github.map(LoginProvider.GitHub(_, client)).toList
    val registered = apps.collect { case app if app.access != Access.Public =>
      val groups = app.access match
        case Access.Members(groups) => groups
        case _                      => Set.empty[String]
      val base = host.publicUrl(app.subdomain)
      RegisteredApp(app.name, groups, s"$base${AuthCore.CallbackPath}", Option.when(app.servesMcp)(s"$base${AuthCore.McpPath}"),
        anyoneSignedIn = app.access == Access.SignedIn, preferredLogin = app.preferredLogin, title = app.title,
        grantGives = app.grantGives,
        // The base domain's app also answers on www. (see Host), so it may sign people in there.
        otherCallbackUrls = Option.when(app.subdomain.isEmpty)(s"${host.publicUrl("www")}${AuthCore.CallbackPath}").toSet)
    }
    ZIO.logInfo(
      s"Central sign-in: ${(providers.map(_.label) ++ sender.map(_ => "email links") ++ Option.when(config.devLogin)("dev login")).mkString(", ")}; " +
        s"members-only apps: ${registered.map(a => a.name + a.mcpResource.fold("")(_ => " (with MCP)")).mkString(", ")}"
    ) *> AuthCore.make(config, grants, identities, providers, host.publicUrl(Subdomain), secureCookies = !host.isLocal, registered,
      sender)

  /** The MCP authorization server half of the auth app: client lookup, and (tests) loopback
    * metadata documents.
    */
  def clients(core: AuthCore, client: Client, allowLoopbackMetadata: Boolean = false): UIO[ClientResolver] =
    ClientResolver.make(core.signer, client, allowLoopbackMetadata)
