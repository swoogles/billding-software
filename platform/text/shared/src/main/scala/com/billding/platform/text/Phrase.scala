package com.billding.platform.text

/** Putting words together the way a person would. */
object Phrase:
  /** "1 item", "3 items"; `many` for a word that doesn't just take an s: `count(n, "person", "people")`. */
  def count(n: Int, one: String, many: String = ""): String = s"$n ${plural(n, one, many)}"

  /** The word alone: "item", "items". */
  def plural(n: Int, one: String, many: String = ""): String =
    if n == 1 then one else if many.nonEmpty then many else one + "s"

  /** "milk", "milk and eggs", "milk, eggs and bread". */
  def and(parts: Seq[String]): String = parts match
    case Seq()    => ""
    case Seq(one) => one
    case _        => parts.init.mkString(", ") + " and " + parts.last

  /** What's wrong, as one line for the person who sent it (the first three, if there are more):
    * "Choose a piece; that's too long", or with `lead`, "That file can't be used: it has no dancers."
    */
  def problems(found: Seq[String], lead: String = ""): String =
    val said = found.take(3).mkString("; ")
    if lead.isEmpty then said.capitalize else s"$lead: $said."

  /** The parts that say something, with a dot between: "2 lb · Produce". */
  def dotted(parts: String*): String = parts.filter(_.nonEmpty).mkString(" · ")

/** A place in a song or video, or how long it lasts, in minutes and seconds. */
object MinSec:
  /** "1:26". */
  def format(seconds: Double): String = f"${whole(seconds) / 60}%d:${whole(seconds) % 60}%02d"

  /** "1:26.5", always with the tenth (cut off, not rounded, so a running clock never shows a moment early). */
  def tenths(seconds: Double): String =
    // The nudge keeps 12.7 (really 12.6999…) at .7.
    val t = math.floor(math.max(0, seconds) * 10 + 1e-6).toLong
    f"${t / 600}%d:${t / 10 % 60}%02d.${t % 10}%d"

  /** To the nearest tenth, shown only when there is one: "1:26", "1:26.5". */
  def short(seconds: Double): String = tenths(math.round(math.max(0, seconds) * 10) / 10.0).stripSuffix(".0")

  private def whole(seconds: Double): Int = math.max(0, seconds).toInt
