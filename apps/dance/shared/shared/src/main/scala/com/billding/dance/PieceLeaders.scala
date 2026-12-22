package com.billding.dance

import com.billding.platform.text.*
import zio.json.*

/** Someone who leads a piece: they post its videos, to-dos and cues. `email` is canonical (the
  * one spelling the sign-in uses), so it matches however they sign in, Google or emailed link.
  */
final case class PieceLeader(piece: String, email: String) derives JsonCodec

/** The admin's view: every piece's leaders, and the people who have signed in to the dance app. */
final case class LeaderBoard(leaders: List[PieceLeader], people: List[String]) derives JsonCodec

/** Adding or removing one leader, as typed or picked. */
final case class LeaderForm(piece: String, email: String) derives JsonCodec

object PieceLeader:

  /** Why this can't be saved, if it can't. The email is canonicalized by the server first. */
  def problems(f: LeaderForm): List[String] =
    List(
      Option.when(Butte.piece(f.piece).isEmpty)(s"there's no piece called ${f.piece}"),
      Option.when(!EmailAddress.looksValid(f.email))("that doesn't look like an email address"),
    ).flatten

  /** What a person may post for: every piece, or the ones they lead. */
  def all: Set[String] = Butte.pieces.map(_.id).toSet
