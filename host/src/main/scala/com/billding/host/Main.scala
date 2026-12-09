package com.billding.host

import co.wtf.openspaces.OpenSpacesApp
import com.billding.cbbus.CbBusApp
import com.billding.traffichost.TrafficApp
import com.billding.santa.SantaApp
import com.billding.lines.LinesApp
import com.billding.dd.DistributedDiscussionApp
import com.billding.familyhello.FamilyHelloApp
import com.billding.sayings.{SayingsApp, SayingsOldAddress}
import com.billding.feasts.FeastsApp
import com.billding.school.SchoolApp
import com.billding.platform.auth.CentralAuth
import com.billding.platform.hosting.{Host, HostConfig, HostLogging, HostedApp}
import zio.*

/** The one deployable: every app, each at its own subdomain, with central sign-in at
  * auth.<domain>. Adding an app means adding it here and to the `host` project's dependencies in
  * build.sbt.
  */
object Main extends ZIOAppDefault:

  val apps: List[HostedApp] = List(
    OpenSpacesApp,
    FamilyHelloApp,
    DistributedDiscussionApp,
    SayingsApp,
    SayingsOldAddress,
    FeastsApp,
    SchoolApp,
    CbBusApp,
    TrafficApp,
    SantaApp,
    LinesApp,
  )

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
