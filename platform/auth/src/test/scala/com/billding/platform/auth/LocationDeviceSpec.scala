package com.billding.platform.auth

import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.test.*

object LocationDeviceSpec extends ZIOSpecDefault:
  def spec = test("persistent device preference survives a new store, can be replaced and revoked") {
    val owner = "ana@example.org"
    ZIO.scoped {
      for
        pool <- TestDatabase.pool("auth")
        first = IdentityStore.Postgres(pool)
        empty <- first.locationDevice(owner)
        _ <- first.setLocationDevice(owner, Some("a"))
        afterRestart = IdentityStore.Postgres(pool)
        saved <- afterRestart.locationDevice(owner)
        other <- afterRestart.locationDevice("bob@example.org")
        _ <- afterRestart.setLocationDevice(owner, Some("b"))
        replaced <- first.locationDevice(owner)
        _ <- first.setLocationDevice(owner, None)
        cleared <- afterRestart.locationDevice(owner)
      yield assertTrue(empty.isEmpty, saved.contains("a"), other.isEmpty, replaced.contains("b"), cleared.isEmpty)
    }
  } @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore)
