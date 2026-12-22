package com.billding.platform.hosting

import zio.*

import java.nio.file.Files
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*

/** Running another program (ffmpeg, ffprobe) and waiting for it. */
object Command:
  /** It couldn't start, took too long, or exited with an error. `detail` has the last lines it
    * wrote to stderr, where most programs explain themselves.
    */
  final case class Failed(command: List[String], detail: String)
      extends Exception(s"${command.headOption.getOrElse("command")} failed: $detail")

  /** What it wrote to stdout. It's stopped after `timeout`, and when the fiber is interrupted. */
  def bytes(command: List[String], timeout: Duration = 10.minutes): IO[Failed, Array[Byte]] =
    ZIO.attemptBlockingInterrupt {
      // Through files rather than pipes, so a program that writes a lot can't get stuck waiting for us.
      val (out, err) = (Files.createTempFile("command", ".out"), Files.createTempFile("command", ".err"))
      try
        val p = ProcessBuilder(command.asJava).redirectInput(ProcessBuilder.Redirect.from(java.io.File("/dev/null")))
          .redirectOutput(out.toFile).redirectError(err.toFile).start()
        try
          if !p.waitFor(timeout.toMillis, TimeUnit.MILLISECONDS) then throw Failed(command, s"took over ${timeout.render}")
        finally p.destroyForcibly(): Unit
        if p.exitValue != 0 then
          val said = String(Files.readAllBytes(err)).linesIterator.toList.takeRight(20).mkString("\n")
          throw Failed(command, s"exit code ${p.exitValue}${if said.isEmpty then "" else s"\n$said"}")
        Files.readAllBytes(out)
      finally { Files.deleteIfExists(out); Files.deleteIfExists(err): Unit }
    }.mapError {
      case f: Failed => f
      case e         => Failed(command, e.getMessage)
    }

  /** The same, as text. */
  def text(command: List[String], timeout: Duration = 10.minutes): IO[Failed, String] = bytes(command, timeout).map(String(_))

  /** For a program run for what it does, not what it says. */
  def run(command: List[String], timeout: Duration = 10.minutes): IO[Failed, Unit] = bytes(command, timeout).unit
