package com.billding.santa

import scala.util.Random

/** Drawing names: everyone gives once and receives once, and never within their own household. */
object Draw:
  final case class Pair(giver: Member, receiver: Member)

  /** A random valid draw that also keeps out every (giver email, receiver email) in `avoid`:
    * last year's pairs and the organizer's never-pair rules. Greedy random picks can paint
    * themselves into a corner, so a dead end starts over; a household holding more than half the
    * people can never work, and is refused at once.
    */
  def apply(people: List[Member], avoid: Set[(String, String)] = Set.empty, random: Random = Random()): Either[String, List[Pair]] =
    val largest = people.groupBy(_.household).values.map(_.size).maxOption.getOrElse(0)
    if people.size < 2 then Left("A draw needs at least two people.")
    else if people.map(_.email).distinct.size != people.size then Left("Someone is listed twice.")
    else if largest * 2 > people.size then
      Left(s"Can't draw: one household has $largest of the ${people.size} people, so some of them would have to draw each other.")
    else
      people.find(p => people.forall(r => r.household == p.household || avoid((p.email, r.email)))) match
        case Some(stuck) => Left(s"${stuck.name} has nobody left to draw: everyone outside their household is ruled out.")
        case None =>
          people.find(r => people.forall(p => p.household == r.household || avoid((p.email, r.email)))) match
            case Some(stuck) => Left(s"Nobody can draw ${stuck.name}: everyone outside their household is ruled out.")
            case None =>
              Iterator.continually(attempt(people, avoid, random)).take(10_000).collectFirst { case Some(pairs) => pairs }
                .toRight(
                  if avoid.isEmpty then "Couldn't find a draw that works after 10,000 tries."
                  else "Couldn't find a draw that keeps to these rules after 10,000 tries. Allow last year's pairs, or remove a never-pair."
                )

  private def attempt(people: List[Member], avoid: Set[(String, String)], random: Random): Option[List[Pair]] =
    val givers = random.shuffle(people)
    givers.foldLeft(Option((List.empty[Pair], people))) {
      case (Some((pairs, open)), giver) =>
        val eligible = open.filter(r => r.household != giver.household && !avoid((giver.email, r.email)))
        Option.when(eligible.nonEmpty) {
          val receiver = eligible(random.nextInt(eligible.size))
          (Pair(giver, receiver) :: pairs, open.filterNot(_ == receiver))
        }
      case (None, _) => None
    }.map(_._1.reverse)

/** The members list as typed or pasted: one person per line, `name, email, household`. */
object Members:
  private val EmailPattern = "^[^@\\s,]+@[^@\\s,]+\\.[^@\\s,]+$".r

  def normalizeEmail(email: String): String = com.billding.platform.hosting.Emails.canonical(email)

  /** The people, and a problem for each line that isn't one (naming the line, not repeating it). */
  def parse(lines: String): (List[Member], List[String]) =
    val parsed = lines.linesIterator.zipWithIndex.map((line, i) => (line.trim, i + 1)).filter(_._1.nonEmpty).map { (line, n) =>
      line.split(",").map(_.trim).toList match
        case List(name, email, household) if name.nonEmpty && household.nonEmpty =>
          if EmailPattern.matches(email.trim) then Right(Member(name, normalizeEmail(email), household))
          else Left(s"Line $n: the email address doesn't look right.")
        case List(_, _, _) => Left(s"Line $n: the name and household can't be blank.")
        case fields        => Left(s"Line $n: expected name, email, household but found ${fields.size} part(s).")
    }.toList
    val members  = parsed.collect { case Right(m) => m }
    val repeated = members.groupBy(_.email).collect { case (email, ms) if ms.size > 1 => s"${ms.head.name}'s email is listed ${ms.size} times." }
    (members.distinctBy(_.email), parsed.collect { case Left(p) => p } ++ repeated)
