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
    test("two fingers turn or pinch, whichever passes first, and never both") {
      import Trackpad.Twist
      val f = Trackpad.Feel()
      def at(deg: Double, r: Double) = ((r * math.cos(math.toRadians(deg)), r * math.sin(math.toRadians(deg))),
        (-r * math.cos(math.toRadians(deg)), -r * math.sin(math.toRadians(deg))))
      val turning = Trackpad.TwoFingers(f, (100.0, 0.0), (-100.0, 0.0))
      val wobble  = turning.update(at(4, 103)._1, at(4, 103)._2)        // under both thresholds
      val turned  = turning.update(at(30, 115)._1, at(30, 115)._2)      // turns past 8° first...
      val stays   = turning.update(at(30, 160)._1, at(30, 160)._2)      // ...so spreading later doesn't pinch
      val pinching = Trackpad.TwoFingers(f, (100.0, 0.0), (-100.0, 0.0))
      pinching.update(at(2, 120)._1, at(2, 120)._2)
      val pinched = pinching.update(at(40, 150)._1, at(40, 150)._2)
      val stepped = Trackpad.TwoFingers(f.copy(turnStep = math.toRadians(15)), (100.0, 0.0), (-100.0, 0.0))
        .update(at(22, 100)._1, at(22, 100)._2)
      def near(t: Twist, deg: Double) = t match { case Twist.Turn(a) => math.abs(math.toDegrees(a) - deg) < 0.01; case _ => false }
      assertTrue(wobble == Twist.Undecided, near(turned, 30), near(stays, 30),
        pinched.match { case Twist.Pinch(k) => math.abs(k - 1.5) < 1e-9; case _ => false }, near(stepped, 15), turned.label == "↻ 30°", Twist.Pinch(1.25).label == "⤢ 1.25×")
    },
    test("a turn or pinch moves points around the pivot; the centre is the group's middle") {
      import Trackpad.Twist
      val (x, y) = Twist.Turn(math.Pi / 2)((3.0, 1.0), (1.0, 1.0))
      assertTrue(math.abs(x - 1) < 1e-9, math.abs(y - 3) < 1e-9,
        Twist.Pinch(2)((2.0, 0.0), (1.0, 0.0)) == (3.0, 0.0), Twist.Undecided((5.0, 5.0), (0.0, 0.0)) == (5.0, 5.0),
        Trackpad.centre(List((0.0, 0.0), (2.0, 4.0))) == (1.0, 2.0))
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
