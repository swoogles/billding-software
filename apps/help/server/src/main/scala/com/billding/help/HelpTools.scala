package com.billding.help

import com.billding.platform.hosting.AppTool
import com.billding.platform.hosting.AppTool.Field
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json

object HelpTools:
  private val me = URL.root / "api" / "me"
  val all = List(
    AppTool("check_in_options", "Start a private check-in. Ask which group fits, then offer its words. Ask one question at a time and let the user choose. Never infer a feeling.") { (ctx, _) =>
      ctx.json[State](Request.get(me)).map(s => Json.Obj("revision" -> Json.Str(s.revision),
        "groups" -> Json.Arr(Chunk.fromIterable(s.library.branches.map(b =>
          Json.Obj("label" -> Json.Str(b.label), "words" -> Json.Arr(Chunk.fromIterable(
            Feelings.sample(s.library, s.library.branches.indexOf(b), Feelings.seed(s.moments.size, java.time.LocalDate.now().toEpochDay),
              s.moments.take(5).map(_.word).toSet, 8).map(Json.Str(_))))))))).toJson)
    },
    AppTool("record_check_in", "Save only the user's chosen feeling privately after they agree. Use the current check_in_options revision. Never retry a stale choice automatically.",
      List(Field("revision", "Revision from check_in_options.", "rev"),
        Field("group", "Chosen group label.", "Good"), Field("word", "Chosen word in that group.", "Calm")), writes = true) { (ctx, args) =>
      for
        s <- ctx.json[State](Request.get(me))
        _ <- ZIO.fail("Check-in options changed. Start again.").unless(s.revision == args("revision"))
        group = s.library.branches.indexWhere(_.label.equalsIgnoreCase(args("group")))
        word = Option.when(group >= 0)(Feelings.pool(s.library, group)).flatMap(_.find(_.equalsIgnoreCase(args("word"))))
        _ <- ZIO.fail("Choose a group and word from check_in_options.").when(word.isEmpty)
        change: Change = Change.Record(CheckIn(group, 0, word))
        saved <- ctx.json[State](Request.put(me / s.revision, Body.fromString(change.toJson)))
      yield saved.moments.headOption.toJson
    },
  )
