package com.billding.platform.hosting

import zio.*
import zio.http.*
import zio.http.ChannelEvent.Read
import zio.test.*

object LiveUpdatesSpec extends ZIOSpecDefault:
  /** `routes` on a free local port, for the scope. */
  private def serve(routes: Routes[Any, Response]) =
    for
      bound <- Promise.make[Throwable, Int]
      _     <- (Server.install(routes).flatMap(bound.succeed) *> ZIO.never)
                 .provide(Server.defaultWith(_.binding("127.0.0.1", 0)))
                 .forkScoped
      port  <- bound.await
    yield port

  /** A page watching `key`: what it hears goes in the queue. */
  private def watch(port: Int, key: String) =
    for
      heard <- Queue.unbounded[String]
      beats <- Promise.make[Nothing, Unit]
      page   = Handler.webSocket(_.receiveAll {
                 case Read(WebSocketFrame.Text(text)) => (if text == LiveUpdates.Beat then beats.succeed(()) else heard.offer(text)).unit
                 case _                               => ZIO.unit
               })
      url   <- ZIO.fromEither(URL.decode(s"ws://127.0.0.1:$port/live/$key"))
      _     <- ZIO.serviceWithZIO[Client](_.url(url).socket(page))
      _     <- beats.await // each page gets a beat straight away
    yield heard

  def spec = suite("LiveUpdates")(
    test("a page gets hello once subscribed, then only its own key's messages") {
      for
        live  <- LiveUpdates.make[String, String]
        port  <- serve(Routes(Method.GET / "live" / string("key") -> handler((key: String, _: Request) => live.watch(key, s"hello $key"))))
        a     <- watch(port, "a")
        b     <- watch(port, "b")
        helloA <- a.take
        helloB <- b.take
        _     <- live.publish("b", "for b")
        _     <- live.publish("a", "for a")
        gotA  <- a.take
        gotB  <- b.take
        restA <- a.takeAll
      yield assertTrue(helloA == "\"hello a\"", helloB == "\"hello b\"", gotA == "\"for a\"", gotB == "\"for b\"", restA.isEmpty)
    },
    test("a change nobody published is noticed by looking, and said once") {
      for
        live  <- LiveUpdates.make[String, String]
        data  <- Ref.make("one")
        port  <- serve(Routes(Method.GET / "live" / string("key") -> handler((key: String, _: Request) => live.watch(key, "hello", look = Some(data.get)))))
        a     <- watch(port, "a")
        hello <- a.take
        _     <- ZIO.sleep(LiveUpdates.LookEvery.plusMillis(500))
        quiet <- a.takeAll
        _     <- data.set("two")
        again <- a.take
        _     <- ZIO.sleep(LiveUpdates.LookEvery.plusMillis(500))
        rest  <- a.takeAll
      yield assertTrue(hello == "\"hello\"", quiet.isEmpty, again == "\"hello\"", rest.isEmpty)
    },
  ).provide(Client.default, Scope.default) @@ TestAspect.withLiveClock @@ TestAspect.timeout(30.seconds)
