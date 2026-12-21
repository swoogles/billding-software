package com.billding.platform.push

import com.billding.platform.testkit.TestDatabase
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.Base64
import zio.*
import zio.test.*

object WebPushSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore
  private def vault  = Vault(new Array[Byte](32))
  private val apple  = "https://web.push.apple.com/abc"
  private val google = "https://fcm.googleapis.com/fcm/send/xyz"

  def spec = suite("Web Push")(
    test("only the known push services, over https, with a plain path") {
      assertTrue(
        WebPush.valid(apple), WebPush.valid(google), WebPush.valid("https://updates.push.services.mozilla.com/wpush/v2/q"),
        !WebPush.valid("https://fcm.googleapis.com@example.org/test"), !WebPush.valid("http://localhost/"),
        !WebPush.valid("http://web.push.apple.com/abc"), !WebPush.valid("https://web.push.apple.com/"),
        !WebPush.valid("https://web.push.apple.com/a/../b"), !WebPush.valid("https://web.push.apple.com/a#x"),
        !WebPush.valid("https://example.com/push"), !WebPush.valid("https://web.push.apple.com:8443/a"),
      )
    },
    test("a vault opens what it sealed only under the same label and key") {
      val v = vault
      val sealedBytes = v.seal("push:ana", "secret".getBytes(UTF_8))
      assertTrue(
        new String(v.open("push:ana", sealedBytes), UTF_8) == "secret",
        scala.util.Try(v.open("push:bill", sealedBytes)).isFailure,
        scala.util.Try(Vault(Array.fill(32)(1.toByte)).open("push:ana", sealedBytes)).isFailure,
      )
    },
    test("a derived vault is the same for one app and key, different for another app, none without a key") {
      val env  = Map("AUTH_SIGNING_KEY" -> Base64.getEncoder.encodeToString(Array.fill(32)(7.toByte)))
      val box  = Vault.derived(env, "list").get.seal("x", Array[Byte](1, 2))
      assertTrue(
        Vault.derived(env, "list").get.open("x", box).toList == List[Byte](1, 2),
        scala.util.Try(Vault.derived(env, "other").get.open("x", box)).isFailure,
        Vault.derived(Map.empty, "list").isEmpty,
        Vault.derived(Map("AUTH_SIGNING_KEY" -> "c2hvcnQ="), "list").isEmpty,
      )
    },
    test("keys survive a restart, and a request carries no payload and a VAPID header") {
      ZIO.scoped {
        for
          ds    <- TestDatabase.pool("push_test")
          push  <- WebPush.load(ds, "push_test", vault, "https://app.example.com")
          again <- WebPush.load(ds, "push_test", vault, "https://app.example.com")
          request = push.request(apple, Instant.parse("2026-12-21T12:00:00Z"))
        yield assertTrue(
          push.publicKey == again.publicKey,
          request.bodyPublisher().get().contentLength() == 0,
          request.headers().firstValue("Authorization").get().startsWith("vapid t="),
          request.headers().firstValue("Authorization").get().endsWith("k=" + push.publicKey),
        )
      }
    } @@ withDb,
    test("unreadable keys fail, unless asked to replace them") {
      ZIO.scoped {
        for
          ds       <- TestDatabase.pool("push_test")
          first    <- WebPush.load(ds, "push_test", vault, "https://app.example.com")
          other     = Vault(Array.fill(32)(3.toByte))
          refused  <- WebPush.load(ds, "push_test", other, "https://app.example.com").either
          replaced <- WebPush.load(ds, "push_test", other, "https://app.example.com", replaceUnreadable = true)
        yield assertTrue(refused.isLeft, replaced.publicKey != first.publicKey)
      }
    } @@ withDb,
    test("push reaches only the chosen subscribed people, forgets gone ones, and keeps going after a failure") {
      ZIO.scoped {
        for
          ds   <- TestDatabase.pool("push_test")
          subs  = PushSubscriptions(ds, "push_test", vault)
          bad  <- subs.save("eve", "https://example.com/x").either
          _    <- subs.save("ana", apple)
          _    <- subs.save("bill", google)
          _    <- subs.save("cy", "https://web.push.apple.com/gone")
          _    <- subs.save("dee", "https://web.push.apple.com/broken")
          sent <- Ref.make(List.empty[String])
          pusher = Pusher(subs, e =>
            if e.endsWith("gone") then ZIO.fail(WebPush.Gone(410))
            else if e.endsWith("broken") then ZIO.fail(RuntimeException("503"))
            else sent.update(e :: _), "push_test")
          n     <- pusher.push(Set("ana", "cy", "dee", "nobody"))
          got   <- sent.get
          cy    <- subs.has("cy")
          dee   <- subs.has("dee")
          _     <- subs.remove("ana")
          ana   <- subs.has("ana")
        yield assertTrue(bad.isLeft, n == 1, got == List(apple), !cy, dee, !ana)
      }
    } @@ withDb,
  )
