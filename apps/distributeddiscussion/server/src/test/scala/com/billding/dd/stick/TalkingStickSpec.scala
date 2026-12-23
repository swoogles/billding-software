package com.billding.dd.stick

import com.augustnagro.magnum.*
import com.billding.dd.TestDiscussion
import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.test.*

object TalkingStickSpec extends ZIOSpecDefault:
  private def on(name: String)(f: (TestDiscussion, TalkingStick) => Task[TestResult]) =
    test(name)(ZIO.scoped(TestDiscussion.make.flatMap(d => f(d, TalkingStick(d.ds)))))

  def spec = suite("TalkingStick")(
    on("one person holds the stick at a time; the other sees who") { (d, stick) =>
      for
        a     <- stick.claim(d.id, d.ann)
        b     <- stick.claim(d.id, d.bob)
        again <- stick.claim(d.id, d.ann)
        state <- stick.getState(d.id)
      yield assertTrue(a.isRight, b == Left(d.ann), again == a, state == StickState(Some(d.ann), false))
    },
    on("of many asking at once, one gets it") { (d, stick) =>
      ZIO.foreachPar((1 to 20).toList)(i => stick.claim(d.id, if i % 2 == 0 then d.ann else d.bob).map(_.isRight -> i % 2)).map { got =>
        assertTrue(got.filter(_._1).map(_._2).distinct.size == 1)
      }
    },
    on("a claim not turned into a recording within the timeout lapses") { (d, stick) =>
      for
        _       <- stick.claim(d.id, d.ann)
        _       <- d.later(5.1)
        late    <- stick.startRecording(d.id, d.ann)
        bobGets <- stick.claim(d.id, d.bob)
      yield assertTrue(!late, bobGets.isRight)
    },
    on("a recording holds the stick for up to the maximum, then frees it") { (d, stick) =>
      for
        _      <- stick.claim(d.id, d.ann)
        _      <- d.later(4)
        ok     <- stick.startRecording(d.id, d.ann)
        _      <- d.later(20)
        during <- stick.getState(d.id)
        _      <- d.later(10.1)
        after  <- stick.getState(d.id)
      yield assertTrue(ok, during == StickState(Some(d.ann), true), after.heldBy.isEmpty)
    },
    on("only the holder can start recording or release") { (d, stick) =>
      for
        _       <- stick.claim(d.id, d.ann)
        started <- stick.startRecording(d.id, d.bob)
        _       <- stick.release(d.id, d.bob)
        stillA  <- stick.getState(d.id)
        _       <- stick.release(d.id, d.ann)
        freed   <- stick.getState(d.id)
      yield assertTrue(!started, stillA.heldBy.contains(d.ann), freed.heldBy.isEmpty)
    },
    on("sticks in different discussions are independent") { (d, stick) =>
      (stick.claim(d.id, d.ann) *> stick.claim(d.other, d.bob)).map(b => assertTrue(b.isRight))
    },
    on("a cooldown counts down in whole seconds and then ends") { (d, stick) =>
      for
        _      <- stick.setCooldown(d.id, d.ann, 30)
        start  <- stick.isOnCooldown(d.id, d.ann)
        _      <- d.later(29)
        last   <- stick.isOnCooldown(d.id, d.ann)
        others <- stick.isOnCooldown(d.id, d.bob)
        _      <- d.later(1)
        done   <- stick.isOnCooldown(d.id, d.ann)
      yield assertTrue(start.contains(30), last.contains(1), others.isEmpty, done.isEmpty)
    },
    on("pages hear of a turn taken, run out, or a recording sent straight to the database") { (d, stick) =>
      for
        free    <- stick.look(d.id)
        _       <- stick.claim(d.other, d.bob)
        quiet   <- stick.look(d.id)
        _       <- stick.claim(d.id, d.ann)
        taken   <- stick.look(d.id)
        _       <- d.later(6)
        lapsed  <- stick.look(d.id)
        _       <- ZIO.attemptBlocking(connect(d.ds)(sql"""INSERT INTO segments (id, discussion_id, participant_id, duration_seconds, storage_key, state)
                     VALUES (gen_random_uuid(), ${d.id}, ${d.ann}, 3, 'x', 'waiting')""".update.run()))
        sent    <- stick.look(d.id)
      yield assertTrue(quiet == free, List(free, taken, lapsed, sent).distinct.size == 4)
    },
  ) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom
