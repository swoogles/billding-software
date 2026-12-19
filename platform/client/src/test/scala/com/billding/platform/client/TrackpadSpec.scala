package com.billding.platform.client

import zio.test.*

object TrackpadSpec extends ZIOSpecDefault:
  private val steady = Trackpad.Feel(unitsPerWidth = 8, boost = false, step = 0.5)

  def spec = suite("Trackpad, Nearest and History")(
    test("a slide across the whole pad moves unitsPerWidth, snapped to the step") {
      val g = Trackpad.Glide(steady, padWidth = 400, Trackpad.Limits.None)
      g.slide(400, 0, 500)
      val across = g.snapped
      g.slide(-30, 60, 500) // 0.6 left, 1.2 down: lands on the nearest half
      assertTrue(across == (8.0, 0.0), g.snapped == (7.5, 1.0))
    },
    test("a fast swipe goes further than a slow one, and nothing passes the limits") {
      val slow = Trackpad.Glide(steady.copy(boost = true), 400, Trackpad.Limits.None)
      val fast = Trackpad.Glide(steady.copy(boost = true), 400, Trackpad.Limits.None)
      slow.slide(100, 0, 1000); fast.slide(100, 0, 20)
      val held = Trackpad.Glide(steady, 400, Trackpad.Limits(-1, 2, -0.5, 0))
      held.slide(4000, 4000, 500)
      assertTrue(fast.snapped._1 > slow.snapped._1, held.snapped == (2.0, 0.0))
    },
    test("sliding unsnapped shows the exact spot but still lands on a step") {
      val g = Trackpad.Glide(steady.copy(snapWhileSliding = false), 400, Trackpad.Limits.None)
      g.slide(15, 0, 500)
      assertTrue(g.shown == (0.3, 0.0), g.snapped == (0.5, 0.0))
    },
    test("a tap near an edge nudges one step that way; the middle does nothing") {
      val l = Trackpad.Limits.None
      assertTrue(
        Trackpad.nudge(steady, 0.97, 0.5, l).contains((0.5, 0.0)),
        Trackpad.nudge(steady, 0.02, 0.5, l).contains((-0.5, 0.0)),
        Trackpad.nudge(steady, 0.5, 0.05, l).contains((0.0, -0.5)),
        Trackpad.nudge(steady, 0.5, 0.95, l).contains((0.0, 0.5)),
        Trackpad.nudge(steady, 0.5, 0.5, l).isEmpty,
        Trackpad.nudge(steady, 0.97, 0.5, Trackpad.Limits(0, 0, 0, 0)).contains((0.0, 0.0)),
      )
    },
    test("a tap picks the nearest thing, or every thing tied under the finger") {
      val pts = List(("a", 0.0, 0.0), ("b", 0.2, 0.0), ("c", 3.0, 0.0))
      assertTrue(
        Nearest.pick(pts, 2.8, 0, reach = 0.6, tie = 0.5) == List("c"),
        Nearest.pick(pts, 0.1, 0, reach = 0.6, tie = 0.5) == List("a", "b"),
        Nearest.pick(pts, 1.5, 0, reach = 0.6, tie = 0.5).isEmpty,
      )
    },
    test("undo gives back what was remembered, newest first") {
      val h = History[Int](limit = 2)
      h.remember(1); h.remember(2); h.remember(3)
      assertTrue(h.undo().contains(3), h.undo().contains(2), h.undo().isEmpty)
    },
  )
