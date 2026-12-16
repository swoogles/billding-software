package com.billding.sayings

import com.billding.platform.hosting.AppTool
import com.billding.platform.hosting.AppTool.Field
import zio.*
import zio.http.*
import zio.json.*

object SayingsTools:
  val all = List(
    AppTool("add_saying", "Save a new family saying exactly as supplied. The signed-in user is the submitter. Ask which family if ambiguous.",
      List(Field("text", "The quote or story, up to 5000 characters.", "Clouds are sky pillows."),
        Field("familyId", "ID from my_families. Omit if you belong to only one family.", "f1", optional = true),
        Field("speaker", "Optional child name or ID, separate from the submitter. Put other attribution in the text.", "Sam", optional = true)),
      writes = true) { (ctx, args) =>
      for
        families <- ctx.json[List[Api.RefView]](Request.get(URL.root / "api" / "families"))
        family <- ZIO.fromOption(args.get("familyId") match
          case Some(id) => families.find(_.id == id)
          case None => Option.when(families.size == 1)(families.head)
        ).orElseFail("Choose a family from my_families.")
        _ <- ZIO.fail("The saying is longer than 5000 characters.").when(args("text").length > 5000)
        body = Api.NewSaying(family.id, args("text"), args.get("speaker"))
        result <- ctx.request(Request.post(URL.root / "api" / "sayings", Body.fromString(body.toJson)))
      yield result
    },
  )
