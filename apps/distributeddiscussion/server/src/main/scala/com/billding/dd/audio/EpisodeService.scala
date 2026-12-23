package com.billding.dd.audio

import com.billding.dd.db.*
import com.billding.platform.hosting.{Command, FileStore}
import zio.*

import java.nio.file.{Files, Path}
import java.util.UUID

/** Where a discussion's audio is, in the bucket or a folder. Blood's version knows these too. */
object AudioKeys:
  def raw(discussion: UUID, segment: UUID): String       = s"$discussion/$segment.webm"
  def processed(discussion: UUID, segment: UUID): String = s"$discussion/processed/$segment.mp3"
  def draft(discussion: UUID): String                    = s"$discussion/episode_draft.mp3"

  /** iPhones record MP4, everything else WebM. */
  def typeOf(key: String): String =
    if key.endsWith(".mp3") then "audio/mpeg" else if key.endsWith(".mp4") then "audio/mp4" else "audio/webm"

/** Cleans up recordings and joins them into the episode so far. A recording is saved first, as
  * 'waiting'; this makes it 'ready', whichever version of the app it was sent to.
  */
trait EpisodeService:
  /** Cleans one up now, unless that's been done: how it stands afterwards. */
  def process(segment: UUID): Task[Option[SegmentRow]]
  /** Every one that's waiting. */
  def catchUp: Task[Unit]

final class EpisodeServiceLive(processor: AudioProcessor, segments: SegmentRepo, files: FileStore, one: Semaphore) extends EpisodeService:

  // One at a time, so two never join the same episode at once, and ffmpeg never runs twice over.
  def process(segment: UUID): Task[Option[SegmentRow]] =
    one.withPermit {
      segments.find(segment).flatMap {
        case Some(s) if s.state == "waiting" => clean(s) *> segments.find(segment)
        case other                           => ZIO.succeed(other)
      }
    }

  def catchUp: Task[Unit] =
    segments.waiting.flatMap(ZIO.foreachDiscard(_) { s =>
      // One that failed for now (the bucket didn't answer) is still waiting, and mustn't hold up the rest.
      process(s.id).catchAll(e => warn("dd-audio-waiting", s, e))
    })

  private def clean(s: SegmentRow): Task[Unit] =
    ZIO.scoped {
      for
        dir <- folder
        raw  = dir.resolve(s"raw.${s.storageKey.split('.').last}")
        mp3  = dir.resolve("clean.mp3")
        got <- files.get(s.storageKey)
        _   <- got match
                 case None => warn("dd-audio-missing", s, Exception("the recording isn't there")) *> segments.settle(s.id, "raw", s.durationSeconds)
                 case Some(bytes) =>
                   (ZIO.attemptBlocking(Files.write(raw, bytes)) *> processor.processSegment(raw, mp3)).foldZIO(
                     {
                       // Not something it can read: the recording itself stands.
                       case e: Command.Failed => warn("dd-audio-processing", s, e) *> segments.settle(s.id, "raw", s.durationSeconds)
                       case e                 => ZIO.fail(e)
                     },
                     // Silence throughout leaves nothing to join.
                     result => if result.processedDuration < 0.1 then segments.settle(s.id, "raw", s.durationSeconds) else
                       for
                         _ <- save(mp3, AudioKeys.processed(s.discussionId, s.id))
                         // The episode has it before anyone's told it's ready.
                         _ <- join(s, dir).catchAll(e => warn("dd-episode", s, e))
                         _ <- segments.settle(s.id, "ready", result.processedDuration)
                         _ <- ZIO.logInfo(f"Cleaned up a recording: ${result.originalDuration}%.1fs to ${result.processedDuration}%.1fs") @@
                                ZIOAspect.annotated("segment", s.id.toString)
                       yield (),
                   )
      yield ()
    }

  /** The episode so far: every one that's ready, and this one, in the order they were said. */
  private def join(added: SegmentRow, dir: Path): Task[Unit] =
    for
      all   <- segments.findByDiscussion(added.discussionId).map(_.filter(s => s.state == "ready" || s.id == added.id))
      parts <- ZIO.foreach(all) { s =>
                 files.get(AudioKeys.processed(s.discussionId, s.id)).flatMap {
                   // Under a kilobyte there's no sound in it.
                   case Some(bytes) if bytes.length > 1000 =>
                     val at = dir.resolve(s"${s.id}.mp3")
                     ZIO.attemptBlocking(Files.write(at, bytes)).as(Some(at))
                   case _ => ZIO.none
                 }
               }.map(_.flatten)
      draft  = dir.resolve("episode.mp3")
      _     <- (processor.concatenateSegments(parts, draft) *> save(draft, AudioKeys.draft(added.discussionId))).when(parts.nonEmpty)
    yield ()

  private def save(from: Path, key: String) =
    ZIO.attemptBlocking(Files.readAllBytes(from)).flatMap(files.put(key, _, AudioKeys.typeOf(key)))

  private val folder: ZIO[Scope, Throwable, Path] =
    ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("discuss")))(dir =>
      ZIO.attemptBlocking {
        Files.list(dir).forEach(f => Files.deleteIfExists(f): Unit)
        Files.deleteIfExists(dir)
      }.ignore)

  private def warn(stage: String, s: SegmentRow, e: Throwable) =
    ZIO.logWarning(s"A recording: ${e.getMessage}") @@ ZIOAspect.annotated("stage" -> stage, "segment" -> s.id.toString)

object EpisodeService:
  val layer: URLayer[AudioProcessor & SegmentRepo & FileStore, EpisodeService] = ZLayer {
    for
      processor <- ZIO.service[AudioProcessor]
      segments  <- ZIO.service[SegmentRepo]
      files     <- ZIO.service[FileStore]
      one       <- Semaphore.make(1)
    yield EpisodeServiceLive(processor, segments, files, one)
  }
