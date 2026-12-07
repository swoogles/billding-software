package com.billding.dd.storage

import zio.*
import java.nio.file.{Files, Path, Paths}
import java.util.UUID

trait AudioStorage:
  def save(discussionId: UUID, segmentId: UUID, data: Array[Byte]): Task[String]
  def load(storageKey: String): Task[Array[Byte]]
  def delete(storageKey: String): Task[Unit]
  def getUrl(storageKey: String): Task[String]

// Recordings on local disk (DD_AUDIO_DIR; a Fly volume in production)
class LocalAudioStorage(baseDir: Path) extends AudioStorage:
  
  def save(discussionId: UUID, segmentId: UUID, data: Array[Byte]): Task[String] =
    ZIO.attempt {
      val discussionDir = baseDir.resolve(discussionId.toString)
      Files.createDirectories(discussionDir)
      
      val filename = s"${segmentId}.webm"
      val filePath = discussionDir.resolve(filename)
      Files.write(filePath, data)
      
      // Return storage key (relative path)
      s"${discussionId}/${filename}"
    }

  def load(storageKey: String): Task[Array[Byte]] =
    ZIO.attemptBlocking {
      val filePath = baseDir.resolve(storageKey).normalize()
      // Keys come from URLs: never read outside the audio directory.
      if !filePath.startsWith(baseDir.normalize()) then throw IllegalArgumentException(s"not an audio key: $storageKey")
      Files.readAllBytes(filePath)
    }

  def delete(storageKey: String): Task[Unit] =
    ZIO.attempt {
      val filePath = baseDir.resolve(storageKey)
      Files.deleteIfExists(filePath)
    }.unit

  def getUrl(storageKey: String): Task[String] =
    // For local dev, return a relative URL served by our backend
    ZIO.succeed(s"/audio/${storageKey}")

object AudioStorage:
  val layer: ZLayer[com.billding.dd.DdConfig, Nothing, AudioStorage] =
    ZLayer.fromFunction((config: com.billding.dd.DdConfig) => LocalAudioStorage(config.audioDir))
