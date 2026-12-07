package com.billding.host

import co.wtf.openspaces.OpenSpacesApp
import com.billding.familyhello.FamilyHelloApp
import com.billding.platform.hosting.{Host, HostConfig, HostLogging, HostedApp}
import zio.*

/** The one deployable: every app, each at its own subdomain. Adding an app means adding it here
  * and to the `host` project's dependencies in build.sbt.
  */
object Main extends ZIOAppDefault:

  val apps: List[HostedApp] = List(
    OpenSpacesApp,
    FamilyHelloApp,
  )

  override val bootstrap: ZLayer[ZIOAppArgs, Any, Any] = HostLogging.bootstrap

  override def run =
    ZIO
      .fromEither(HostConfig.fromEnv(sys.env))
      .mapError(problem => IllegalStateException(s"Host configuration: $problem"))
      .tapError(e => ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage", "host-config"))
      .flatMap(config => Host.serve(config, apps))
