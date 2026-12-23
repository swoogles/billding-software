package com.billding.dd

import com.billding.platform.hosting.Command
import com.billding.platform.text.*
import zio.*

import java.nio.file.{Files, Path, Paths}
import scala.util.Try

/** DistributedDiscussion's settings, from the environment.
  *
  *   - DD_AUDIO_DIR: where audio lives without a bucket, and where it was before it. Required in production, where it
  *     must be on a persistent volume; locally it defaults to ~/.billding/distributed-discussion/audio.
  *   - FFMPEG_PATH, FFPROBE_PATH: the audio tools, by default whatever is on the PATH.
  */
final case class DdConfig(audioDir: Path, ffmpegPath: String, ffprobePath: String)

object DdConfig:
  /** Every problem with the settings, by variable name. `isLocal`: running on a developer's machine. */
  def fromEnv(env: Map[String, String], isLocal: Boolean): Either[List[String], DdConfig] =
    val audioDir: Either[String, Path] =
      env.setting("DD_AUDIO_DIR") match
        case Some(dir) =>
          Try(Paths.get(dir)).toEither.left.map(_ => s"DD_AUDIO_DIR is not a valid path: $dir")
            .filterOrElse(_.isAbsolute, s"DD_AUDIO_DIR must be an absolute path, not $dir")
        case None if isLocal => Right(Paths.get(java.lang.System.getProperty("user.home"), ".billding", "distributed-discussion", "audio"))
        case None            => Left("DD_AUDIO_DIR is not set: point it at the persistent volume that holds recordings")
    audioDir match
      case Right(dir)   => Right(DdConfig(dir, env.setting("FFMPEG_PATH").getOrElse("ffmpeg"), env.setting("FFPROBE_PATH").getOrElse("ffprobe")))
      case Left(problem) => Left(List(problem))

  /** Checks at startup what recording needs: a writable audio directory, and ffmpeg and ffprobe
    * that run. Fails with every problem at once.
    */
  def check(config: DdConfig): IO[List[String], Unit] =
    val dir = ZIO.attemptBlocking {
      Files.createDirectories(config.audioDir)
      val probe = Files.createTempFile(config.audioDir, ".write-check", "")
      Files.delete(probe)
    }.mapError(e => s"DD_AUDIO_DIR ${config.audioDir} isn't a writable directory: ${e.getMessage}").either
    def tool(variable: String, path: String) =
      Command.run(List(path, "-version"), timeout = 20.seconds).mapError(e => s"$variable: couldn't run $path -version (${e.detail.take(300)})").either
    ZIO.collectAll(List(dir, tool("FFMPEG_PATH", config.ffmpegPath), tool("FFPROBE_PATH", config.ffprobePath)))
      .flatMap { results =>
        val problems = results.collect { case Left(p) => p }
        if problems.isEmpty then ZIO.unit else ZIO.fail(problems)
      }
