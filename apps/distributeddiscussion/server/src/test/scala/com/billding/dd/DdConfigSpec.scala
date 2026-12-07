package com.billding.dd

import zio.*
import zio.test.*

import java.nio.file.Files

object DdConfigSpec extends ZIOSpecDefault:
  def spec = suite("DdConfig")(
    test("production needs DD_AUDIO_DIR; locally it has a default") {
      assertTrue(
        DdConfig.fromEnv(Map.empty, isLocal = false).left.exists(_.exists(_.startsWith("DD_AUDIO_DIR is not set"))),
        DdConfig.fromEnv(Map.empty, isLocal = true).exists(_.audioDir.toString.endsWith(".billding/distributed-discussion/audio")),
        DdConfig.fromEnv(Map("DD_AUDIO_DIR" -> "relative/dir"), isLocal = true).left.exists(_.exists(_.contains("absolute"))),
      )
    },
    test("the startup check names every problem: an unwritable directory and missing tools") {
      for
        file     <- ZIO.attemptBlocking(Files.createTempFile("not-a-dir", ""))
        problems <- DdConfig.check(DdConfig(file, "/nonexistent/ffmpeg", "/nonexistent/ffprobe")).flip
      yield assertTrue(
        problems.size == 3,
        problems.exists(_.startsWith("DD_AUDIO_DIR")),
        problems.exists(_.startsWith("FFMPEG_PATH")),
        problems.exists(_.startsWith("FFPROBE_PATH")),
      )
    },
  )
