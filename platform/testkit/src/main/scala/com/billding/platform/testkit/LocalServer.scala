package com.billding.platform.testkit

import zio.*
import zio.http.*

/** An app's real routes on a free local port, for browser tests. */
object LocalServer:
  /** Serves `routes` until the scope closes; the base URL (`http://127.0.0.1:<port>`). */
  def serve(routes: Routes[Any, Response]): ZIO[Scope, Throwable, String] =
    for
      bound <- Promise.make[Throwable, Int]
      _     <- (Server.install(claimed(routes)).flatMap(bound.succeed) *> ZIO.never)
                 .provide(Server.defaultWith(_.binding("127.0.0.1", 0)))
                 .tapError(bound.fail(_))
                 .forkScoped
      port  <- bound.await
    yield s"http://127.0.0.1:$port"

  /** Cookies [[Chromium.phone]] sets for each gate header it signs in with (`billding-test-claim-X-Billding-Email`):
    * Chromium leaves extra headers off a WebSocket's handshake, so a live-update socket would
    * otherwise arrive signed out. Test servers only; the real gate strips and sets these headers.
    */
  val ClaimCookie = "billding-test-claim-"

  /** `routes`, with any claim cookie turned back into its header when the header isn't there. */
  private def claimed(routes: Routes[Any, Response]): Routes[Any, Response] =
    routes.transform(_.contramap[Request] { request =>
      request.cookies.toList.foldLeft(request) { (r, c) =>
        val header = c.name.drop(ClaimCookie.length)
        if c.name.startsWith(ClaimCookie) && !r.headers.contains(header) then r.addHeader(header, java.net.URLDecoder.decode(c.content, "UTF-8"))
        else r
      }
    })

  /** Routes that need their own address (an app's `context.publicUrl`, URLs it hands out): the
    * port is bound first, then `build` gets the base URL, and its routes answer from then on.
    * Returns the base URL.
    */
  def serveAt(build: String => ZIO[Scope, Throwable, Routes[Any, Response]]): ZIO[Scope, Throwable, String] =
    for
      routes <- Promise.make[Nothing, Routes[Any, Response]]
      base   <- serve(Routes(RoutePattern.any -> handler((request: Request) => routes.await.flatMap(r => ZIO.scoped(r.runZIO(request))))))
      built  <- build(base)
      _      <- routes.succeed(built)
    yield base

  /** A server started now, for a test written outside ZIO; [[Running.stop]] ends it. */
  final class Running private[LocalServer] (val baseUrl: String, shutdown: () => Unit):
    def stop(): Unit = shutdown()

  /** Starts the routes `build` makes (an app's `routes(context)`), and keeps them up until stopped. */
  def start(build: ZIO[Scope, Throwable, Routes[Any, Response]]): Running =
    Unsafe.unsafe { implicit unsafe =>
      val runtime = Runtime.default
      val (fiber, url) = runtime.unsafe.run(
        for
          ready <- Promise.make[Throwable, String]
          fiber <- ZIO.scoped(build.flatMap(serve).flatMap(ready.succeed) *> ZIO.never)
                     .tapError(ready.fail(_))
                     .forkDaemon
          url   <- ready.await
        yield (fiber, url)
      ).getOrThrowFiberFailure()
      Running(url, () => runtime.unsafe.run(fiber.interrupt).getOrThrowFiberFailure(): Unit)
    }
