package com.billding.help

import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.{AppContext, SignedInUser}
import com.billding.platform.push.Vault
import com.billding.platform.testkit.{Calls, LocalServer}
import zio.*
import zio.http.*
import zio.http.ChannelEvent.Read
import zio.json.*
import zio.test.*

object ReminderSpec extends ZIOSpecDefault:
  def spec = test("a scheduled check-in reaches an open page with no private payload") {
    ZIO.scoped {
      val owner = "member@example.org"
      val context = AppContext("http://localhost", who => ZIO.succeed(who == owner))
      for
        ds <- TestDatabase.pool("help")
        routes <- HelpApp.build(ds, Vault(new Array[Byte](32)), context)
        base <- LocalServer.serve(routes.transform(_.contramap[Request](_.removeHeader("Origin").addHeader("Origin", context.publicUrl))))
        messages <- Queue.unbounded[String]
        listener = Handler.webSocket(_.receiveAll {
          case Read(WebSocketFrame.Text(t)) if t != com.billding.platform.hosting.LiveUpdates.Beat => messages.offer(t).unit
          case _ => ZIO.unit
        })
        url <- ZIO.fromEither(URL.decode(base.replace("http:", "ws:") + "/api/live"))
        _ <- ZIO.serviceWithZIO[Client](_.url(url).addHeader(SignedInUser.HeaderName, owner).socket(listener))
        hello <- messages.take
        initial <- Calls.call(routes, Method.GET, "/api/me", Some(owner))
        rev = initial._2.fromJson[State].toOption.get.revision
        set: Change = Change.Daily(Some(com.billding.help.Schedule("00:01", "UTC", None)))
        response <- Calls.call(routes, Method.PUT, "/api/me/" + rev, Some(owner), set.toJson)
        _ <- TestClock.adjust(61.seconds)
        prompt <- messages.take
      yield assertTrue(hello == "\"hello\"", response._1 == Status.Ok, prompt == "\"daily\"")
    }
  }.provide(Client.default) @@ TestAspect.timeout(20.seconds) @@
    (if TestDatabase.available then TestAspect.identity else TestAspect.ignore)
