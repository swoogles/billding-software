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
    test("ticked rows at the end leave their groups for one last group, and a group left empty goes") {
      val dairy = Group(Some("Dairy"), List(Row(4, "Milk", checked = true)))
      assertTrue(
        arrange(List(dairy, produce), Ticked.AtEnd("Done")).map(g => (g.heading, g.open.map(_.id))) ==
          List((Some("Produce"), List(1, 3)), (Some("Done"), List(4, 2))),
        arrange(List(Group(Some("Bakery"), List(Row(5, "Bread")))), Ticked.AtEnd("Done")).map(_.heading) == List(Some("Bakery")),
      )
    },
    test("a group with nothing in it isn't shown, but one with everything ticked is") {
      val allDone = Group(None, List(Row("a", "Milk", checked = true)))
      assertTrue(
        arrange(List(empty, produce), Ticked.Folded).map(_.heading) == List(Some("Produce")),
        arrange(List(allDone), Ticked.Folded).map(g => (g.open.size, g.folded.size)) == List((0, 1)),
      )
    },
    test("a drag is sideways only once it's moved and more across than down") {
      assertTrue(
        Swipe.sideways(3, 2).isEmpty,
        Swipe.sideways(20, 5).contains(true),
        Swipe.sideways(-20, 5).contains(true),
        Swipe.sideways(6, 30).contains(false),
        Swipe.sideways(10, 10).contains(false), // a diagonal is left to the page's scrolling
      )
    },
    test("a swipe counts past 35% of the row's width, only a way that has an action, and the row never goes past its width") {
      val w = 390.0
      assertTrue(
        Swipe.outcome(0.34 * w, w, right = true, left = true).isEmpty,
        Swipe.outcome(0.36 * w, w, right = true, left = true).contains(Swipe.Way.Right),
        Swipe.outcome(-0.36 * w, w, right = true, left = true).contains(Swipe.Way.Left),
        Swipe.outcome(-0.9 * w, w, right = true, left = false).isEmpty,
        Swipe.outcome(200, 0, right = true, left = true).isEmpty,
        Swipe.offset(500, w, right = true, left = true) == w,
        Swipe.offset(-500, w, right = true, left = true) == -w,
        Swipe.offset(-100, w, right = true, left = false) == 0.0,
        Swipe.offset(100, w, right = false, left = true) == 0.0,
      )
    },
  )
