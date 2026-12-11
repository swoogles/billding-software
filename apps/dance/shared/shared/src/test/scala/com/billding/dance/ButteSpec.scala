package com.billding.dance

import zio.json.*
import zio.test.*

import java.time.OffsetDateTime
import scala.util.Try

object ButteSpec extends ZIOSpecDefault:
  def spec = suite("Butte")(
    test("every date reads, ends after it starts, and is in order") {
      val parsed = Butte.events.map(e => (Try(OffsetDateTime.parse(e.start)).toOption, Try(OffsetDateTime.parse(e.end)).toOption))
      assertTrue(
        parsed.forall { case (s, e) => s.isDefined && e.isDefined && e.get.isAfter(s.get) },
        Butte.events.map(_.start) == Butte.events.map(_.start).sorted,
        Butte.events.map(_.id).distinct.size == Butte.events.size,
      )
    },
    test("every piece a date, video, link or to-do names exists") {
      val ids = Butte.pieces.map(_.id).toSet
      assertTrue(
        Butte.events.flatMap(_.pieces).forall(ids),
        Butte.videos.map(_.piece).forall(ids),
        Butte.links.flatMap(_.piece).forall(ids),
        Butte.todos.flatMap(_.piece).forall(ids),
        Butte.todos.map(_.id).distinct.size == Butte.todos.size,
      )
    },
    test("the rehearsal counts match the calendar") {
      def count(p: String) = Butte.events.count(e => e.kind == Kind.Rehearsal && e.pieces == Set(p))
      assertTrue(count(Butte.Uprising) == 7, count(Butte.Disco) == 9, Butte.opening.start.startsWith("2027-02-18T16:30"))
    },
    test("showings and shows involve everyone; a rehearsal only its piece") {
      val rehearsal = Butte.events.find(_.kind == Kind.Rehearsal).get
      assertTrue(
        Butte.opening.involves(Set.empty),
        rehearsal.involves(rehearsal.pieces),
        !rehearsal.involves(Set("someone-else")),
      )
    },
    test("prefs are checked, and old saves without newer fields still read") {
      val fine = Prefs(Set(Butte.Uprising), own = List(OwnTodo("a", "Buy skates")))
      assertTrue(
        Prefs.problems(fine).isEmpty,
        Prefs.problems(fine.copy(pieces = Set("ballet"))).exists(_.contains("ballet")),
        Prefs.problems(fine.copy(own = List(OwnTodo("a", " ")))).nonEmpty,
        Prefs.problems(fine.copy(own = List(OwnTodo("a", "x"), OwnTodo("a", "y")))).nonEmpty,
        """{"pieces":["uprising"]}""".fromJson[Prefs] == Right(Prefs(Set(Butte.Uprising))),
      )
    },
    test("map links search for the place") {
      assertTrue(Butte.Gunnison.mapUrl == "https://www.google.com/maps/search/?api=1&query=Gunnison+Arts+Center%2C+Gunnison%2C+CO")
    },
  )
