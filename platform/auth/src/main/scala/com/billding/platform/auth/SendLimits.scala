package com.billding.platform.auth

import zio.*

/** Keeps sign-in emails from becoming a way to spam someone, or to use up the sending account's
  * daily quota (about 500 a day on Gmail): per address, one a minute and five an hour; in all,
  * fifty an hour. In memory, so a restart forgets: fine at this scale.
  */
final class SendLimits(sent: Ref[Map[String, List[Long]]]):
  import SendLimits.*

  /** Records a send to `email` at `now` if the limits allow it; otherwise says which limit. */
  def tryTake(email: String, now: Long): UIO[Either[String, Unit]] =
    sent.modify { all =>
      val recent    = all.view.mapValues(_.filter(_ > now - 3600)).filter(_._2.nonEmpty).toMap
      val forEmail  = recent.getOrElse(email, Nil)
      val total     = recent.values.map(_.size).sum
      val refusal =
        if forEmail.exists(_ > now - 60) then Some("one a minute per address")
        else if forEmail.size >= PerAddressPerHour then Some(s"$PerAddressPerHour an hour per address")
        else if total >= TotalPerHour then Some(s"$TotalPerHour an hour in all")
        else None
      refusal match
        case Some(limit) => (Left(limit), recent)
        case None        => (Right(()), recent.updated(email, now :: forEmail))
    }

object SendLimits:
  val PerAddressPerHour = 5
  val TotalPerHour      = 50

  def make: UIO[SendLimits] = Ref.make(Map.empty[String, List[Long]]).map(SendLimits(_))
