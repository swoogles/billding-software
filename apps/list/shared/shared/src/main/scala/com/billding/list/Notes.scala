package com.billding.list

import zio.json.*

/** What each person keeps in List: a list, to start with. Change it to whatever the app is for;
  * it's saved as JSON (platform/db's UserDocs), so there's no table to migrate.
  */
final case class Notes(items: List[String] = Nil) derives JsonCodec

object Notes:
  val MaxItems = 200
  val MaxText  = 200

  /** Tidies what came in, or says what's wrong with it (shown to the person). */
  def check(in: Notes): Either[List[String], Notes] =
    val clean = Notes(in.items.map(_.trim).filter(_.nonEmpty))
    List(
      Option.when(clean.items.size > MaxItems)(s"at most $MaxItems items"),
      Option.when(clean.items.exists(_.length > MaxText))(s"each item is at most $MaxText characters"),
    ).flatten match
      case Nil      => Right(clean)
      case problems => Left(problems)
