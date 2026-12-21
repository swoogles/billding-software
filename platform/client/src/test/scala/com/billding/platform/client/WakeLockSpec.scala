package com.billding.platform.client

import zio.test.*

object WakeLockSpec extends ZIOSpecDefault:
  import WakeLock.Step

  def spec = suite("WakeLock")(
    test("held only while wanted and on screen; asked again when shown again") {
      assertTrue(
        WakeLock.step(wanted = true, visible = true, held = false) == Step.Acquire,
        WakeLock.step(wanted = true, visible = true, held = true) == Step.Nothing,
        WakeLock.step(wanted = false, visible = true, held = true) == Step.Release,
        WakeLock.step(wanted = true, visible = false, held = true) == Step.Release,
        WakeLock.step(wanted = true, visible = false, held = false) == Step.Nothing,
        WakeLock.step(wanted = false, visible = false, held = false) == Step.Nothing,
      )
    },
  )
