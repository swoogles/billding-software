package com.billding.dance

import zio.json.*
import zio.test.*

object ModelSpec extends ZIOSpecDefault:
  // The dance-formations tools' piece.json, cut down: numbers for times, extra fields, a note.
  val fromTools =
    """{"stage": {"half_width": 7, "half_depth": 5, "wing": 2, "snap": 0.5, "axes": "u = left/right"},
      | "teams": {"X": [1, 2], "O": [3]},
      | "formations": [
      |  {"name": "1a", "hold": 0.5, "transition": 0.8, "X": [[0.5, -1.0], [1, 0]], "O": [[-2.0, -0.5]], "note": "start"},
      |  {"name": "1b", "hold": "2c", "transition": "1e", "X": [[1, 0], [0.5, -1.0, 2]], "O": [[-2, 0]]}
      | ]}""".stripMargin

  def spec = suite("Dance model")(
    test("reads the tools' piece.json, numbers as seconds and counts as written") {
      val p = fromTools.fromJson[Piece]
      assertTrue(
        p.isRight,
        p.toOption.get.formations.map(_.hold.text) == List("0.5", "2c"),
        p.toOption.get.formations(1).X(1) == List(0.5, -1.0, 2.0),
        p.toOption.get.formations.head.note.contains("start"),
        Piece.problems(p.toOption.get).isEmpty,
      )
    },
    test("writes JSON the tools read back: X and O spot lists, times as text") {
      val json = Piece.starter().toJson
      assertTrue(json.contains("\"X\":[["), json.contains("\"hold\":\"4c\""), json.fromJson[Piece] == Right(Piece.starter()))
    },
    test("timings: counts, eights and seconds") {
      assertTrue(
        Timing("4c").seconds(0.5).contains(2.0),
        Timing("1e").seconds(0.5).contains(4.0),
        Timing("1.5").seconds(0.5).contains(1.5),
        Timing("soon").seconds(0.5).isEmpty,
      )
    },
    test("problems name the formation and what's wrong") {
      val p  = Piece.starter()
      val f  = p.formations.head
      val bad = p.copy(formations = List(f.copy(X = f.X.tail), f.copy(name = "far", O = List(99.0, 0.0) :: f.O.tail), f.copy(name = "t", hold = Timing("soon"))))
      val ps = Piece.problems(bad)
      assertTrue(
        ps.exists(_.contains("team X has 12 dancers but 11 spots")),
        ps.exists(_.contains("far: a spot (99.0, 0.0) is off the stage")),
        ps.exists(_.contains("t: the hold time \"soon\"")),
        Piece.problems(p).isEmpty,
        Piece.problems(p.copy(formations = Nil)).nonEmpty,
      )
    },
    test("the walk between formations is the shortest total, with no swapped paths") {
      // Two dancers side by side moving forward: each walks straight ahead rather than crossing.
      val from = List(List(-1.0, 0.0), List(1.0, 0.0))
      val to   = List(List(1.0, 2.0), List(-1.0, 2.0))
      val big  = (0 until 9).toList.map(i => List(i.toDouble, 0.0))
      assertTrue(
        Matching.walk(from, to) == Vector(1, 0),
        Matching.walk(big, big.reverse) == (0 until 9).map(i => 8 - i).toVector,
        Matching.walk(Nil, Nil).isEmpty,
      )
    },
  )
