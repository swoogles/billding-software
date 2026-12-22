package com.billding.help

import com.billding.platform.hosting.AppTool
import com.billding.platform.hosting.AppTool.Field
import zio.*
import zio.http.*
import zio.json.*

object HelpTools:
  private val me = URL.root / "api" / "me"

  /** The words to offer in each group, for the revision they were drawn from. */
  private final case class Group(label: String, words: Seq[String]) derives JsonEncoder
  private final case class Options(revision: String, groups: List[Group]) derives JsonEncoder

  val all = List(
    AppTool("check_in_options", "Start a private check-in. Ask which group fits, then offer its words. Ask one question at a time and let the user choose. Never infer a feeling.") { (ctx, _) =>
      ctx.json[State](Request.get(me)).map(s =>
        val seed   = Feelings.seed(s.moments.size, java.time.LocalDate.now().toEpochDay)
        val recent = s.moments.take(5).map(_.word).toSet
        Options(s.revision, s.library.branches.zipWithIndex.map((b, i) => Group(b.label, Feelings.sample(s.library, i, seed, recent, 8))))
      )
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
        saved <- ctx.put[State](me / s.revision, change)
      yield saved.moments.headOption
    },
  )
