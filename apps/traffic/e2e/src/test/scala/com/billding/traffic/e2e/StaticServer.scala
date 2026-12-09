package com.billding.traffic.e2e

import com.billding.traffichost.TrafficApp
import com.billding.platform.hosting.AppContext
import zio.*
import zio.http.*

/** The app's real server (TrafficApp's routes, with the bundles the build put on the classpath), on a
  * free port, for the browser-driven specs.
  */
final class StaticServer private (shutdown: () => Unit, val port: Int):
  def baseUrl: String = s"http://127.0.0.1:$port"
  def stop(): Unit    = shutdown()

object StaticServer:

  def start(): StaticServer =
    Unsafe.unsafe { implicit unsafe =>
      val runtime = Runtime.default
      val (fiber, port) = runtime.unsafe.run(
        for
          bound <- Promise.make[Throwable, Int]
          fiber <- ZIO.scoped(
                     for
                       routes <- TrafficApp.routes(AppContext("http://127.0.0.1"))
                       port   <- Server.install(routes)
                       _      <- bound.succeed(port)
                       _      <- ZIO.never
                     yield ()
                   ).provide(Server.defaultWith(_.binding("127.0.0.1", 0)))
                     .tapError(bound.fail(_))
                     .forkDaemon
          port  <- bound.await
        yield (fiber, port)
      ).getOrThrowFiberFailure()
      new StaticServer(() => runtime.unsafe.run(fiber.interrupt).getOrThrowFiberFailure(), port)
    }
