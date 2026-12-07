package co.wtf.openspaces

import com.billding.platform.hosting.{AppContext, HostLogging}
import zio._
import zio.http._

/** Runs OpenSpaces on its own, answering on any hostname (localhost, ngrok, *.fly.dev).
  * Development uses this through `sbt ~openspacesServer/runReload`. In production the shared host
  * (host/) serves OpenSpaces alongside the other apps.
  */
object Backend extends ZIOAppDefault {

  override val bootstrap: ZLayer[ZIOAppArgs, Any, Any] = HostLogging.bootstrap

  override def run =
    val port = sys.env
      .getOrElse(
        "PORT",
        throw new IllegalStateException("No value found for $PORT"),
      )
      .toInt

    val requestLogAnnotations =
      Middleware.logAnnotate((req: Request) =>
        Set(
          zio.LogAnnotation("method", req.method.toString),
          zio.LogAnnotation("path", req.path.encode),
        )
      )

    ZIO.scoped {
      for
        routes  <- OpenSpacesApp.routes(AppContext(publicUrl = s"http://localhost:$port"))
        nothing <- Server.serve(routes @@ requestLogAnnotations)
      yield nothing
    }.provideSome[Any](Server.defaultWith(_.port(port)))
}
