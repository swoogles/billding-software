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
    test("YouTube links read however they're pasted, start time included") {
      val id = "dQw4w9WgXcQ"
      assertTrue(
        YouTube.parse(s"https://www.youtube.com/watch?v=$id") == Some((id, 0)),
        YouTube.parse(s"https://m.youtube.com/watch?feature=share&v=$id&t=1m30s") == Some((id, 90)),
        YouTube.parse(s"https://youtu.be/$id?si=abc&t=42") == Some((id, 42)),
        YouTube.parse(s"youtube.com/shorts/$id") == Some((id, 0)),
        YouTube.parse(s"https://www.youtube.com/live/$id?t=1h2m3s") == Some((id, 3723)),
        YouTube.parse(s"https://www.youtube-nocookie.com/embed/$id?start=10") == Some((id, 10)),
        YouTube.parse(s"  $id  ") == Some((id, 0)),
        YouTube.parse("https://vimeo.com/12345") == None,
        YouTube.parse("https://www.youtube.com/watch?v=short") == None,
      )
    },
    test("a video needs a real piece and a YouTube link; its title and description are YouTube's") {
      val details = YouTubeDetails("  Counts 1–32 ", " Watch the arms ")
      val ok = Video.from("v1", VideoForm(Butte.Uprising, "https://youtu.be/dQw4w9WgXcQ?t=5"), details)
      val bad = Video.from("v2", VideoForm("ballet", "https://vimeo.com/1"), details)
      val blank = Video.from("v3", VideoForm(Butte.Uprising, "dQw4w9WgXcQ"), YouTubeDetails(" "))
      assertTrue(
        ok == Right(Video("v1", Butte.Uprising, "Counts 1–32", "dQw4w9WgXcQ", 5, "Watch the arms")),
        bad.left.toOption.get.size == 2,
        blank.toOption.get.title == "Untitled video",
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
