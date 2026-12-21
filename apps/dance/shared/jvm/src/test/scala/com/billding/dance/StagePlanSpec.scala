package com.billding.dance

import zio.test.*

object StagePlanSpec extends ZIOSpecDefault:
  private val plan = StagePlan(StageSize(7, 5, 2), Map("X" -> List(1, 2), "O" -> List(3)), List(
    Formation("Line", hold = 10, transition = 4, dancers = Map("1" -> List(-2, 0), "2" -> List(2, 0), "3" -> List(0, 2))),
    Formation("Wedge", hold = 6, transition = 0, dancers = Map("1" -> List(-2, -2), "2" -> List(2, -2), "3" -> List(0, 4))),
  ))

  def spec = suite("Where everyone is on stage")(
    test("holding, then gliding to the next formation over its transition, then holding there") {
      val start = plan.at(0); val held = plan.at(9.9); val half = plan.at(12); val there = plan.at(15); val after = plan.at(99)
      assertTrue(
        start.formation == "Line", start.moving.isEmpty, start.spots("1") == (-2.0, 0.0),
        held.spots("3") == (0.0, 2.0),
        half.moving.contains("Wedge"), half.spots("1") == (-2.0, -1.0), half.spots("3") == (0.0, 3.0),
        there.formation == "Wedge", there.spots("2") == (2.0, -2.0),
        after.formation == "Wedge", after.spots("3") == (0.0, 4.0),
        plan.at(-5).formation == "Line",
        plan.length == 20.0,
        plan.label("2") == "X2", plan.label("3") == "O1",
      )
    },
    test("reads dance-formations' numbered file, and says what's wrong with anything else") {
      val file = """{"stage":{"half_width":7,"half_depth":5,"wing":2,"snap":0.5,"axes":"…"},"teams":{"X":[1],"O":[2]},
        |"variant":null,"formations":[{"name":"Placeholder 1","hold":17.5,"transition":4.0,"arrive":0.0,
        |"dancers":{"1":[-5,-2],"2":[-5,2]},"note":"placeholder"}]}""".stripMargin
      val missing = file.replace(""","2":[-5,2]""", "")
      assertTrue(
        StagePlan.read(file).map(p => (p.dancers, p.teamOf("2"), p.formations.head.hold)) == Right((List("1", "2"), "O", 17.5)),
        StagePlan.read("""{"formations": []}""").left.exists(_.contains("piece.flat.numbered.json")),
        StagePlan.read(missing).left.exists(_.contains("doesn't place every dancer")),
      )
    },
    test("the real Uprising file reads, if it's on this machine") {
      val path = java.nio.file.Path.of(sys.props("user.home"), "Repositories/dance-formations/piece.flat.numbered.json")
      val read = scala.util.Try(java.nio.file.Files.readString(path)).toOption.map(StagePlan.read)
      assertTrue(read.forall(r => r.exists(p => p.dancers.size == 18 && p.formations.size > 10)))
    },
  )
