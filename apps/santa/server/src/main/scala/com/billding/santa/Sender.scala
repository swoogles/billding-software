package com.billding.santa

import com.billding.platform.text.*
import com.billding.platform.mail.Mailer
import zio.*

/** Sends the assignment letters, one at a time, spaced out like the old script (so a batch to
  * the family doesn't look like spam). Works from the database: anything drawn and not yet
  * emailed goes out, so a restart in the middle of a batch carries on where it stopped.
  */
final class Sender(store: SantaStore, mailer: Mailer, appUrl: String, spacing: SantaConfig.Spacing, wake: Queue[Unit]):

  /** A new draw is in: start sending now rather than at the next check. */
  def poke: UIO[Unit] = wake.offer(()).unit

  def run: UIO[Nothing] =
    (store.nextUnsent.flatMap {
      case None => wake.take.timeout(5.minutes).unit
      case Some(u) =>
        val letter = Letters.render(u.letter, u.giverName, u.receiverName, u.budget, appUrl)
        mailer.sendAs("Santa", u.giverEmail, s"${u.exchange}: your Secret Santa assignment", letter)
          .foldZIO(
            e =>
              (ZIO.logWarning(s"Assignment letter not sent; will retry: ${e.getMessage}") @@ annotations("santa-send-letter")) *>
                store.markFailed(u.drawId, u.giverEmail),
            _ => store.markSent(u.drawId, u.giverEmail) *> (ZIO.logInfo("Assignment letter sent") @@ annotations("santa-send-letter")),
          ) *> Random.nextIntBetween(spacing.min, spacing.max + 1).flatMap(s => ZIO.sleep(s.seconds))
    }.catchAllCause(cause =>
      (ZIO.logErrorCause("Sending assignment letters failed; trying again in a minute", cause) @@ annotations("santa-sender")) *> ZIO.sleep(1.minute)
    )).forever

  private def annotations(stage: String) = ZIOAspect.annotated("stage" -> stage, "app" -> "santa")

object SantaConfig:
  /** Seconds between assignment letters, picked at random in [min, max]. */
  final case class Spacing(min: Int, max: Int)

  /** SANTA_SEND_SPACING_SECONDS, as "120-180" (the default) or one number; "0" sends at once. */
  def spacing(env: Map[String, String]): Either[String, Spacing] =
    env.get("SANTA_SEND_SPACING_SECONDS").flatMap(_.nonBlank) match
      case None => Right(Spacing(120, 180))
      case Some(raw) =>
        raw.split("-").toList.map(_.trim.toIntOption) match
          case List(Some(n)) if n >= 0                          => Right(Spacing(n, n))
          case List(Some(a), Some(b)) if a >= 0 && b >= a       => Right(Spacing(a, b))
          case _ => Left(s"SANTA_SEND_SPACING_SECONDS must be seconds, like 120-180 or 0 (got ${raw.length} chars)")
