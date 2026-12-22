package com.billding.dd

import com.billding.platform.text.*
import zio.*

import java.nio.file.{Files, Path, Paths}
import scala.sys.process.*
import scala.util.Try

/** DistributedDiscussion's settings, from the environment.
  *
  *   - DD_AUDIO_DIR: where recordings and processed audio live. Required in production, where it
  *     must be on a persistent volume; locally it defaults to ~/.billding/distributed-discussion/audio.
  *   - FFMPEG_PATH, FFPROBE_PATH: the audio tools, by default whatever is on the PATH.
  */
final case class DdConfig(audioDir: Path, ffmpegPath: String, ffprobePath: String)

object DdConfig:
  /** Every problem with the settings, by variable name. `isLocal`: running on a developer's machine. */
  def fromEnv(env: Map[String, String], isLocal: Boolean): Either[List[String], DdConfig] =
    def setting(name: String) = env.get(name).flatMap(_.nonBlank)
    val audioDir: Either[String, Path] =
      setting("DD_AUDIO_DIR") match
        case Some(dir) =>
          Try(Paths.get(dir)).toEither.left.map(_ => s"DD_AUDIO_DIR is not a valid path: $dir")
            .filterOrElse(_.isAbsolute, s"DD_AUDIO_DIR must be an absolute path, not $dir")
        case None if isLocal => Right(Paths.get(java.lang.System.getProperty("user.home"), ".billding", "distributed-discussion", "audio"))
        case None            => Left("DD_AUDIO_DIR is not set: point it at the persistent volume that holds recordings")
    audioDir match
      case Right(dir)   => Right(DdConfig(dir, setting("FFMPEG_PATH").getOrElse("ffmpeg"), setting("FFPROBE_PATH").getOrElse("ffprobe")))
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
      ZIO.attemptBlocking {
        val stderr = new StringBuilder
        val exit   = Seq(path, "-version").!(ProcessLogger(_ => (), line => stderr.append(line).append('\n')))
        if exit != 0 then throw RuntimeException(s"exit code $exit: ${stderr.toString.take(300)}")
      }.mapError(e => s"$variable: couldn't run $path -version (${e.getMessage})").either
    ZIO.collectAll(List(dir, tool("FFMPEG_PATH", config.ffmpegPath), tool("FFPROBE_PATH", config.ffprobePath)))
      .flatMap { results =>
        val problems = results.collect { case Left(p) => p }
        if problems.isEmpty then ZIO.unit else ZIO.fail(problems)
      }
