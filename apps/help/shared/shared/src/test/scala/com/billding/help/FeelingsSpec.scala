package com.billding.help

import zio.test.*

object FeelingsSpec extends ZIOSpecDefault:
  private val lib = Library()

  def spec = suite("Fresh check-ins")(
    test("every group has a large pool of distinct short words") {
      assertTrue(Feelings.pools.size == 4, Feelings.pools.forall(_.size >= 40),
        Feelings.pools.forall(p => p.map(_.toLowerCase).distinct.size == p.size),
        Feelings.pools.flatten.forall(w => w.nonEmpty && w.length <= 22),
        Feelings.pools.flatten.map(_.toLowerCase).distinct.size == Feelings.pools.flatten.size)
    },
    test("a sample is stable for a seed, keeps one of the person's words and changes between check-ins") {
      val custom = lib.copy(branches = lib.branches.updated(0, Branch("Good", List("Zesty", "Snug", "Breezy", "Proud"))))
      val a = Feelings.sample(custom, 0, 42, Set.empty)
      val seen = (0 until 40).map(i => Feelings.sample(lib, 2, Feelings.seed(i, 20000), Set.empty)).flatten.toSet
      assertTrue(a == Feelings.sample(custom, 0, 42, Set.empty), a.size == 6, a.distinct.size == 6,
        a.exists(Set("Zesty", "Snug", "Breezy", "Proud")), seen.size > 30)
    },
    test("recent words step aside when there are others to show") {
      val recent = Feelings.sample(lib, 1, 7, Set.empty).toSet
      assertTrue(Feelings.sample(lib, 1, 7, recent).toSet.intersect(recent).isEmpty)
    },
    test("openings, starter names and prompts rotate; renamed groups keep their names") {
      val seeds = 0 until 60
      assertTrue(seeds.map(Feelings.opening).distinct.size > 12,
        seeds.map(Feelings.name(0, "Good", _)).distinct.size > 4,
        seeds.forall(Feelings.name(0, "Joy", _) == "Joy"),
        seeds.map(Feelings.prompt(3, "Annoyed", _)).distinct.size > 20,
        seeds.forall(i => !Feelings.prompt(2, "Sad", i).contains("{word}")))
    },
  )
