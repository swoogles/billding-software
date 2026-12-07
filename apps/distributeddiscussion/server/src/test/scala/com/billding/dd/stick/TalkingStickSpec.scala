package com.billding.dd.stick

import zio.*
import zio.test.*

import java.util.UUID

object TalkingStickSpec extends ZIOSpecDefault:
  private val discussion = UUID.randomUUID()
  private val ann        = UUID.randomUUID()
  private val bob        = UUID.randomUUID()

  def spec = suite("TalkingStick (in memory)")(
    test("one person holds the stick at a time; the other sees who") {
      for
        stick <- TalkingStick.inMemory
        a     <- stick.claim(discussion, ann)
        b     <- stick.claim(discussion, bob)
        again <- stick.claim(discussion, ann)
        state <- stick.getState(discussion)
      yield assertTrue(a.isRight, b == Left(ann), again == a, state.heldBy.contains(ann), state.claimedAt.isDefined)
    },
    test("a claim not turned into a recording within the timeout lapses") {
      for
        stick   <- TalkingStick.inMemory
        _       <- stick.claim(discussion, ann)
        _       <- TestClock.adjust(TalkingStick.ClaimTimeout.plusMillis(1))
        late    <- stick.startRecording(discussion, ann)
        bobGets <- stick.claim(discussion, bob)
      yield assertTrue(!late, bobGets.isRight)
    },
    test("a recording holds the stick for up to the maximum, then frees it") {
      for
        stick  <- TalkingStick.inMemory
        _      <- stick.claim(discussion, ann)
        _      <- TestClock.adjust(4.seconds)
        ok     <- stick.startRecording(discussion, ann)
        _      <- TestClock.adjust(20.seconds)
        during <- stick.getState(discussion)
        _      <- TestClock.adjust(TalkingStick.MaxRecording)
        after  <- stick.getState(discussion)
      yield assertTrue(ok, during.heldBy.contains(ann), during.recordingStartedAt.isDefined, after.heldBy.isEmpty)
    },
    test("only the holder can start recording or release") {
      for
        stick   <- TalkingStick.inMemory
        _       <- stick.claim(discussion, ann)
        started <- stick.startRecording(discussion, bob)
        _       <- stick.release(discussion, bob)
        stillA  <- stick.getState(discussion)
        _       <- stick.release(discussion, ann)
        freed   <- stick.getState(discussion)
      yield assertTrue(!started, stillA.heldBy.contains(ann), freed.heldBy.isEmpty)
    },
    test("sticks in different discussions are independent") {
      val other = UUID.randomUUID()
      for
        stick <- TalkingStick.inMemory
        _     <- stick.claim(discussion, ann)
        b     <- stick.claim(other, bob)
      yield assertTrue(b.isRight)
    },
    test("a cooldown counts down in whole seconds and then ends") {
      for
        stick  <- TalkingStick.inMemory
        _      <- stick.setCooldown(discussion, ann, 30)
        start  <- stick.isOnCooldown(discussion, ann)
        _      <- TestClock.adjust(29500.millis)
        last   <- stick.isOnCooldown(discussion, ann)
        others <- stick.isOnCooldown(discussion, bob)
        _      <- TestClock.adjust(1.second)
        done   <- stick.isOnCooldown(discussion, ann)
      yield assertTrue(start.contains(30), last.contains(1), others.isEmpty, done.isEmpty)
    },
  )
