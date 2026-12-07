package com.billding.platform.hosting

import zio.*
import zio.http.*

/** One app served by the host, reached at `<subdomain>.<base domain>`.
  *
  * The host builds every app once at startup, inside a scope that lasts until shutdown, and sends
  * each request to the app whose subdomain matches the request's `Host` header.
  */
trait HostedApp:
  /** Short name used in logs. */
  def name: String

  /** The label(s) in front of the base domain, e.g. "openspaces" or "hello.family". */
  def subdomain: String

  /** Further full hostnames this app answers on, e.g. a legacy custom domain. */
  def extraHosts: Set[String] = Set.empty

  /** Acquires the app's resources and starts its background jobs, then returns its routes.
    *
    * Anything acquired here should be tied to the given Scope, which closes when the host shuts
    * down. Background fibers must not be children of the fiber running this effect, because that
    * fiber ends as soon as the routes are returned: start them with `forkScoped`.
    */
  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]]

/** What the host tells an app about where it is served. */
final case class AppContext(
  /** The app's public origin, with no trailing slash, e.g. "https://openspaces.billdingsoftware.com". */
  publicUrl: String,
)
