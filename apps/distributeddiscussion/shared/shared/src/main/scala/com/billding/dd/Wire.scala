package com.billding.dd

import zio.json.*

// What the page and the server say to each other: the server encodes these, the page decodes them.

final case class MeReply(id: String, email: Option[String] = None, displayName: Option[String] = None, canCreate: Boolean = false)
    derives JsonCodec

final case class Rename(displayName: String) derives JsonCodec:
  def valid: Either[String, Rename] =
    Some(displayName.trim).filter(n => n.nonEmpty && n.length <= 60).toRight("A name is 1 to 60 characters.").map(Rename(_))

final case class Renamed(displayName: String) derives JsonCodec

final case class CreateDiscussion(topic: String, targetDurationSeconds: Option[Int] = None) derives JsonCodec:
  /** Trimmed, with the default length (10 minutes), or why it won't do. */
  def valid: Either[String, CreateDiscussion] =
    Some(topic.trim).filter(t => t.nonEmpty && t.length <= 200).toRight("A topic is 1 to 200 characters.")
      .map(t => CreateDiscussion(t, Some(targetDurationSeconds.filter(_ > 0).getOrElse(600))))

final case class Created(id: String) derives JsonCodec

final case class DiscussionSummary(
  id: String,
  topic: String,
  status: String,
  segmentCount: Int,
  totalDurationSeconds: Double,
  createdAt: String,
) derives JsonCodec

final case class Discussions(discussions: List[DiscussionSummary]) derives JsonCodec

final case class DiscussionReply(
  id: String,
  topic: String,
  status: String,
  segmentCount: Int,
  totalDurationSeconds: Double,
  stickHeldBy: Option[String] = None,
) derives JsonCodec

/** `ready`: cleaned up, and in the episode. */
final case class SegmentInfo(id: String, durationSeconds: Double, audioUrl: String, ready: Boolean = true) derives JsonCodec
final case class Segments(segments: List[SegmentInfo]) derives JsonCodec

final case class Uploaded(id: String, storageKey: String, processedDuration: Double) derives JsonCodec

final case class Invite(token: String, shareUrl: String) derives JsonCodec

/** The talking stick as the caller sees it. */
final case class StickReply(free: Boolean = false, heldBy: Option[String] = None, recording: Boolean = false, cooldownSeconds: Option[Int] = None)
    derives JsonCodec

final case class Claimed(claimed: Boolean, claimedAt: Option[String] = None, timeoutSeconds: Option[Int] = None) derives JsonCodec
final case class Started(recording: Boolean, maxSeconds: Option[Int] = None) derives JsonCodec
final case class Released(released: Boolean) derives JsonCodec

/** What a discussion's open pages are told (over `/api/discussions/<id>/live`): which part
  * changed, so they fetch just that.
  */
final case class Changed(stick: Boolean = false, segments: Boolean = false) derives JsonCodec
object Changed:
  val Stick      = Changed(stick = true)
  val Everything = Changed(stick = true, segments = true)
