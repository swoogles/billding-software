package com.billding.host

import com.billding.platform.auth.CentralAuth
import com.billding.platform.hosting.{Host, HostConfig, HostLogging, HostedApp}
import zio.*

/** The one deployable: every app, each at its own subdomain, with central sign-in at
  * auth.<domain>. The build finds the apps: an app is in once its folder is.
  */
object Main extends ZIOAppDefault:

  /** Every app under apps/, found by the build (project/AllApps.scala). */
  val apps: List[HostedApp] = AllApps.list

  override val bootstrap: ZLayer[ZIOAppArgs, Any, Any] = HostLogging.bootstrap

  override def run =
    ZIO.scoped {
      for
        config <- ZIO.fromEither(HostConfig.fromEnv(sys.env))
                    .mapError(problem => IllegalStateException(s"Host configuration: $problem"))
                    .tapError(e => ZIO.logError(e.getMessage) @@ ZIOAspect.annotated("stage", "host-config"))
        auth   <- CentralAuth.fromEnv(config, sys.env, apps)
        served <- Host.serve(config, auth.app :: auth.launcher :: apps, auth.gate)
      yield served
    }
