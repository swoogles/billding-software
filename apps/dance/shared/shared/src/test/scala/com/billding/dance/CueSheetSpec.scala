package com.billding.dance

import zio.test.*

object CueSheetSpec extends ZIOSpecDefault:
  private val grid = CueSheet(bpm = 120, firstBeat = 0.5) // a beat every 0.5 s, on the half seconds
  private val intro = Cue("a", "Intro", 0.5)
  private val chevron = Cue("b", "Chevron", 60.5)
  private val sheet = grid.withCue(chevron).withCue(intro)
  private val eight = LeadIn.Default

  def spec = suite("Rehearsal cues")(
    test("marks snap to the nearest beat") {
      assertTrue(grid.snap(60.6) == 60.5, grid.snap(60.8) == 61.0, grid.snap(0.1) == 0.0)
    },
    test("a cue starts one eight early by default, never before the song") {
      assertTrue(sheet.startFor(chevron, eight) == 56.5, sheet.startFor(intro, eight) == 0.0, sheet.startFor(chevron, 0) == 60.5)
    },
    test("nudging moves a whole count") {
      assertTrue(grid.nudge(chevron, -1).at == 60.0, grid.nudge(chevron, 2).at == 61.5)
    },
    test("cues stay in song order") {
      assertTrue(sheet.cues.map(_.id) == List("a", "b"))
    },
    test("the tapped cue stays lit through its lead-in, then playback decides") {
      assertTrue(
        sheet.active(57.0, Some(chevron), eight).contains(chevron),
        sheet.active(57.0, None, eight).contains(intro),
        sheet.active(70.0, Some(intro), eight).contains(chevron),
      )
    },
    test("next cue follows the active one, or is the first") {
      assertTrue(sheet.after(Some(intro)).contains(chevron), sheet.after(Some(chevron)).isEmpty, sheet.after(None).contains(intro))
    },
    test("Uprising starts on its measured grid; other pieces on a plain 120") {
      assertTrue(CueSheet.defaultFor(Butte.Uprising).bpm == 128.0, CueSheet.defaultFor(Butte.Disco).bpm == 120.0)
    },
    test("blank names read Cue; impossible sheets are refused") {
      assertTrue(
        CueSheet.clean(sheet.withCue(intro.copy(name = "  "))).cues.head.name == "Cue",
        CueSheet.problems(sheet).isEmpty,
        CueSheet.problems(sheet.copy(bpm = 0)).nonEmpty,
        CueSheet.problems(sheet.copy(cues = List(intro, intro.copy(at = 3)))).nonEmpty,
        CueSheet.problems(sheet.withCue(Cue("c", "x" * 61, 2))).nonEmpty,
      )
    },
    test("an uploaded song's tempo and beats are measured from it") {
      // 30 s of clicks at 100 BPM (a beat every 0.6 s), the first at 0.3 s, over a little noise
      val rate = 8000
      val rnd = new scala.util.Random(1)
      val samples = Array.tabulate(30 * rate) { i =>
        val sinceBeat = ((i.toDouble / rate - 0.3) % 0.6 + 0.6) % 0.6
        val click = if i >= 0.3 * rate && sinceBeat < 0.02 then 0.8 * math.sin(i * 0.9) else 0.0
        (click + 0.01 * rnd.nextGaussian()).toFloat
      }
      val grid = Beats.find(samples, rate)
      assertTrue(
        grid.exists(g => math.abs(g.bpm - 100) < 0.6),
        grid.exists(g => math.abs(g.firstBeat - 0.3) < 0.03),
        Beats.find(Array.fill(rate)(0f), rate).isEmpty,
      )
    },
    test("the lead-in is the piece's, from the choices; sheets saved without one get an eight") {
      import zio.json.*
      assertTrue(
        """{"cues":[],"bpm":100,"firstBeat":0.2}""".fromJson[CueSheet].map(_.leadIn) == Right(LeadIn.Default),
        CueSheet.problems(sheet.copy(leadIn = 4)).isEmpty,
        CueSheet.problems(sheet.copy(leadIn = 5)).nonEmpty,
      )
    },
    test("times read as minutes and seconds") {
      assertTrue(CueSheet.clock(86.0) == "1:26", CueSheet.clock(5.25, fine = true) == "0:05.2")
    },
  )
