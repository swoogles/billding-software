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
    test("every piece a date, link or to-do names exists") {
      val ids = Butte.pieces.map(_.id).toSet
      assertTrue(
        Butte.events.flatMap(_.pieces).forall(ids),
        Butte.links.flatMap(_.piece).forall(ids),
      )
    },
    test("a video needs a real piece and a title; a file's name gives a starting title") {
      assertTrue(
        Video.problems(Butte.Uprising, "Walk-on").isEmpty,
        Video.problems("ballet", " ").size == 2,
        Video.titleFrom("walk-on_take2.MOV") == "walk on take2",
        Video.titleFrom("IMG_4242") == "IMG 4242",
        Video.megabytes(24_400_000) == "24 MB",
        Video.megabytes(1_300_000_000) == "1.3 GB",
      )
    },
    test("a video moves past its neighbour among those showing, not off either end") {
      val showing = List("a", "b", "c")
      assertTrue(
        Video.neighbour(showing, "b", -1) == Some("a"),
        Video.neighbour(showing, "b", 1) == Some("c"),
        Video.neighbour(showing, "a", -1) == None,
        Video.neighbour(showing, "c", 1) == None,
        Video.neighbour(showing, "z", 1) == None,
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
        Prefs.problems(fine.copy(own = List(OwnTodo("a", "Skates", piece = Some(Butte.Disco))))).isEmpty,
        Prefs.problems(fine.copy(own = List(OwnTodo("a", "Tutu", piece = Some("ballet"))))).nonEmpty,
        Todo.from("t", TodoForm("  Bring knee pads ", Some(Butte.Disco))) == Right(Todo("t", "Bring knee pads", Some(Butte.Disco))),
        Todo.from("t", TodoForm("Bring knee pads")).isLeft,
        Todo.from("t", TodoForm("Bring knee pads", Some(""))).isLeft,
        Todo.from("t", TodoForm("Bring knee pads", Some("unknown"))).isLeft,
        """{"id":"old","text":"Bring knee pads"}""".fromJson[Todo] == Right(Todo("old", "Bring knee pads")),
        Todo.from("t", TodoForm(" ", Some("ballet"))).left.toOption.get.size == 2,
        """{"pieces":["uprising"]}""".fromJson[Prefs] == Right(Prefs(Set(Butte.Uprising))),
      )
    },
    test("map links search for the place") {
      assertTrue(Butte.Gunnison.mapUrl == "https://www.google.com/maps/search/?api=1&query=Gunnison+Arts+Center%2C+Gunnison%2C+CO")
    },
  )
