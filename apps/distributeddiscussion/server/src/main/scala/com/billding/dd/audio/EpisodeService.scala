package com.billding.dd.audio

import zio.*
import com.billding.dd.db.*
import java.nio.file.{Files, Path, Paths}
import java.util.UUID

/**
 * Manages episode assembly:
 * - Processes new segments when uploaded
 * - Maintains "episode so far" concatenated file
 * - Provides access to processed audio
 */
trait EpisodeService:
  /** Process a newly uploaded segment and update the episode draft */
  def processNewSegment(
    discussionId: UUID,
    segmentId: UUID,
    rawData: Array[Byte],
  ): Task[ProcessedSegment]
  
  /** Get the current "episode so far" for a discussion */
  def getEpisodeDraft(discussionId: UUID): Task[Option[Path]]
  
  /** Get a processed segment file */
  def getProcessedSegment(discussionId: UUID, segmentId: UUID): Task[Option[Path]]
  
  /** Rebuild the episode draft (e.g., if a segment was deleted) */
  def rebuildEpisodeDraft(discussionId: UUID): Task[Option[Path]]

case class ProcessedSegment(
  segmentId: UUID,
  rawPath: Path,
  processedPath: Path,
  originalDuration: Double,
  processedDuration: Double,
)

object EpisodeService:
  val layer: ZLayer[AudioProcessor & SegmentRepo & EpisodeStorageConfig, Nothing, EpisodeService] =
    ZLayer.fromFunction(EpisodeServiceLive(_, _, _))

case class EpisodeStorageConfig(
  baseDir: Path,
):
  def rawDir(discussionId: UUID): Path = baseDir.resolve(discussionId.toString).resolve("raw")
  def processedDir(discussionId: UUID): Path = baseDir.resolve(discussionId.toString).resolve("processed")
  def draftPath(discussionId: UUID): Path = baseDir.resolve(discussionId.toString).resolve("episode_draft.mp3")

object EpisodeStorageConfig:
  val layer: ZLayer[com.billding.dd.DdConfig, Nothing, EpisodeStorageConfig] =
    ZLayer.fromFunction((config: com.billding.dd.DdConfig) => EpisodeStorageConfig(config.audioDir))

class EpisodeServiceLive(
  processor: AudioProcessor,
  segmentRepo: SegmentRepo,
  config: EpisodeStorageConfig,
) extends EpisodeService:

  def processNewSegment(
    discussionId: UUID,
    segmentId: UUID,
    rawData: Array[Byte],
  ): Task[ProcessedSegment] =
    for
      // Ensure directories exist
      _ <- ZIO.attempt {
        Files.createDirectories(config.rawDir(discussionId))
        Files.createDirectories(config.processedDir(discussionId))
      }
      
      // Save raw segment
      rawPath = config.rawDir(discussionId).resolve(s"$segmentId.webm")
      _ <- ZIO.attempt(Files.write(rawPath, rawData))
      
      // Process the segment
      processedPath = config.processedDir(discussionId).resolve(s"$segmentId.mp3")
      result <- processor.processSegment(rawPath, processedPath)
      
      _ <- ZIO.logInfo(
        s"Processed segment $segmentId: ${result.originalDuration}s → ${result.processedDuration}s " +
        s"(removed ${result.silenceRemoved}s silence)"
      )
      
      // Update episode draft with all segments
      _ <- rebuildEpisodeDraft(discussionId)
      
    yield ProcessedSegment(
      segmentId = segmentId,
      rawPath = rawPath,
      processedPath = processedPath,
      originalDuration = result.originalDuration,
      processedDuration = result.processedDuration,
    )

  def getEpisodeDraft(discussionId: UUID): Task[Option[Path]] =
    ZIO.attempt {
      val path = config.draftPath(discussionId)
      if Files.exists(path) then Some(path) else None
    }

  def getProcessedSegment(discussionId: UUID, segmentId: UUID): Task[Option[Path]] =
    ZIO.attempt {
      val path = config.processedDir(discussionId).resolve(s"$segmentId.mp3")
      if Files.exists(path) then Some(path) else None
    }

  def rebuildEpisodeDraft(discussionId: UUID): Task[Option[Path]] =
    for
      // Get all segments for this discussion, ordered by creation time
      segments <- segmentRepo.findByDiscussion(discussionId)
      
      result <- if segments.isEmpty then
        ZIO.succeed(None)
      else
        for
          // Get paths to all processed segments that exist and are non-empty
          processedPaths <- ZIO.foreach(segments) { seg =>
            val path = config.processedDir(discussionId).resolve(s"${seg.id}.mp3")
            ZIO.attempt {
              if Files.exists(path) && Files.size(path) > 1000 then // Must be > 1KB to be valid
                Some(path)
              else
                None
            }
          }
          
          existingPaths = processedPaths.flatten
          
          draftPath <- if existingPaths.isEmpty then
            ZIO.logWarning(s"No valid processed segments found for $discussionId") *>
            ZIO.succeed(None)
          else
            for
              outputPath <- ZIO.succeed(config.draftPath(discussionId))
              existingDraftSize <- ZIO.attempt {
                if Files.exists(outputPath) then Files.size(outputPath) else 0L
              }
              
              // Create a temp file first to avoid corrupting existing draft
              tempPath = outputPath.resolveSibling(s"episode_draft_temp_${java.lang.System.currentTimeMillis()}.mp3")
              _ <- processor.concatenateSegments(existingPaths, tempPath)
              
              newSize <- ZIO.attempt(Files.size(tempPath))
              
              // Only replace if new file is valid (non-empty)
              finalPath <- if newSize > 1000 then
                ZIO.attempt {
                  Files.move(tempPath, outputPath, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
                  outputPath
                }
              else
                ZIO.logWarning(s"New episode draft is too small ($newSize bytes), keeping existing") *>
                ZIO.attempt { Files.deleteIfExists(tempPath); outputPath }
              
              _ <- ZIO.logInfo(s"Rebuilt episode draft for $discussionId with ${existingPaths.size} segments (${newSize} bytes)")
            yield Some(finalPath)
        yield draftPath
    yield result
