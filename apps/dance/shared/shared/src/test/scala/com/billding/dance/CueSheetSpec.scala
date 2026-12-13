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
    test("a medley's tempo changes: counts, lead-ins and snaps follow the tempo where they land") {
      // 120 bpm (0.5 s beats) until 10 s, then 60 bpm (1 s beats) from a beat at 10
      val medley = grid.withTempo(Tempo(10, 60, 10))
      val late = Cue("c", "Late", 14)
      assertTrue(
        medley.snap(12.6) == 13.0, medley.snap(4.8) == 5.0,
        medley.startFor(late, 4) == 10.0,
        medley.startFor(late, 6) == 9.0, // the two counts back across the change are half-second ones
        medley.nudge(late, 1).at == 15.0,
        medley.nudge(Cue("d", "Early", 9.5), 1).at == 10.0,
        CueSheet.problems(medley).isEmpty,
        CueSheet.problems(medley.withTempo(Tempo(20, 300, 20))).nonEmpty,
      )
    },
    test("a sheet saved before tempo changes still reads") {
      import zio.json.*
      assertTrue("""{"cues":[],"bpm":100,"firstBeat":0.2}""".fromJson[CueSheet] == Right(CueSheet(bpm = 100, firstBeat = 0.2)))
    },
    test("times read as minutes and seconds") {
      assertTrue(CueSheet.clock(86.0) == "1:26", CueSheet.clock(5.25, fine = true) == "0:05.2")
    },
  )
