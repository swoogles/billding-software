package com.billding.dance

import zio.test.*

object CuesSpec extends ZIOSpecDefault:
  private val setup = MusicSetup(bpm = 120, firstBeat = 0.5) // a beat every 0.5 s, on the half seconds
  private val intro = Cue("a", "Intro", 0.5)
  private val chevron = Cue("b", "Chevron", 60.5)
  private val withCues = setup.withCue(chevron).withCue(intro)

  def spec = suite("Rehearsal music cues")(
    test("marks snap to the nearest beat") {
      assertTrue(setup.snap(60.6) == 60.5, setup.snap(60.8) == 61.0, setup.snap(0.1) == 0.0)
    },
    test("a cue starts one eight early by default, never before the song") {
      assertTrue(withCues.startFor(chevron) == 56.5, withCues.startFor(intro) == 0.0,
        withCues.copy(leadCounts = 0).startFor(chevron) == 60.5)
    },
    test("nudging moves a whole count") {
      assertTrue(setup.nudge(chevron, -1).at == 60.0, setup.nudge(chevron, 2).at == 61.5)
    },
    test("cues stay in song order") {
      assertTrue(withCues.cues.map(_.id) == List("a", "b"))
    },
    test("the tapped cue stays lit through its lead-in, then playback decides") {
      assertTrue(
        withCues.active(57.0, Some(chevron)).contains(chevron),
        withCues.active(57.0, None).contains(intro),
        withCues.active(70.0, Some(intro)).contains(chevron),
      )
    },
    test("next cue follows the active one, or is the first") {
      assertTrue(withCues.after(Some(intro)).contains(chevron), withCues.after(Some(chevron)).isEmpty,
        withCues.after(None).contains(intro))
    },
    test("times read as minutes and seconds") {
      assertTrue(MusicSetup.clock(86.0) == "1:26", MusicSetup.clock(5.25, fine = true) == "0:05.2")
    },
  )
