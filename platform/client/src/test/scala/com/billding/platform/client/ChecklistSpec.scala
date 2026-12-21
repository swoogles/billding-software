package com.billding.platform.client

import zio.test.*

object ChecklistSpec extends ZIOSpecDefault:
  import Checklist.*

  private val produce = Group(Some("Produce"), List(Row(1, "Apples"), Row(2, "Pears", checked = true), Row(3, "Kale")))
  private val empty   = Group(Some("Dairy"), List.empty[Row[Int]])

  def spec = suite("Checklist")(
    test("ticked rows stay in place unless folded, and keep their order") {
      val inPlace = arrange(List(produce), Ticked.InPlace)
      val folded  = arrange(List(produce), Ticked.Folded)
      assertTrue(
        inPlace.map(_.open.map(_.id)) == List(List(1, 2, 3)),
        inPlace.forall(_.folded.isEmpty),
        folded.map(_.open.map(_.id)) == List(List(1, 3)),
        folded.map(_.folded.map(_.id)) == List(List(2)),
      )
    },
    test("a group with nothing in it isn't shown, but one with everything ticked is") {
      val allDone = Group(None, List(Row("a", "Milk", checked = true)))
      assertTrue(
        arrange(List(empty, produce), Ticked.Folded).map(_.heading) == List(Some("Produce")),
        arrange(List(allDone), Ticked.Folded).map(g => (g.open.size, g.folded.size)) == List((0, 1)),
      )
    },
  )
