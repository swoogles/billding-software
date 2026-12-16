package com.billding.dance

import com.billding.platform.hosting.AppTool
import com.billding.platform.hosting.AppTool.Field
import zio.*
import zio.http.*
import zio.json.*
import java.time.OffsetDateTime

object DanceTools:
  private val pieceField = Field("piece", "Piece name or ID.", "Uprising")

  private def piece(value: String) =
    ZIO.fromOption(Butte.pieces.find(p => p.id.equalsIgnoreCase(value) || p.name.equalsIgnoreCase(value)))
      .orElseFail("Choose one of " + Butte.pieces.map(_.name).mkString(", "))

  private def upcoming(kind: Kind, includeCurrent: Boolean = false) =
    Clock.instant.map(now => Butte.events.filter(e => e.kind == kind &&
      OffsetDateTime.parse(if includeCurrent then e.end else e.start).toInstant.isAfter(now)))

  val all = List(
    AppTool("practice_piece", "Return the practice player link for a piece. The user presses Play.", List(pieceField)) { (ctx, args) =>
      piece(args("piece")).map(p => Map("piece" -> p.name, "url" -> s"${ctx.base}/?piece=${p.id}#music").toJson)
    },
    AppTool("rehearsals_left", "Count regular rehearsals for one piece, including any in progress, as on Home.", List(pieceField)) { (_, args) =>
      for
        p <- piece(args("piece"))
        events <- upcoming(Kind.Rehearsal, includeCurrent = true)
      yield Map("remaining" -> events.count(_.pieces(p.id))).toJson
    },
    AppTool("next_showing", "Next choreography showing, with time, venue and notes. Null if the season's showings are over.") { (_, _) =>
      upcoming(Kind.Showing).map(_.headOption.toJson)
    },
    AppTool("next_rehearsal", "Next regular rehearsal across my saved pieces, or for a specified piece. Includes time, piece and venue. Null if none remain.",
      List(pieceField.copy(optional = true))) { (ctx, args) =>
      for
        ids <- args.get("piece") match
          case Some(value) => piece(value).map(p => Set(p.id))
          case None => ctx.json[Prefs](Request.get(URL.root / "api" / "me")).map(_.pieces)
        _ <- ZIO.fail("No saved pieces. Ask which piece to check.").when(ids.isEmpty)
        events <- upcoming(Kind.Rehearsal)
      yield events.find(_.involves(ids)).toJson
    },
  )
