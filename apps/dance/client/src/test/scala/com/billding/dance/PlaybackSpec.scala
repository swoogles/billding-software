package com.billding.dance

import zio.test.*

object PlaybackSpec extends ZIOSpecDefault:
  private val video = Video("a", "uprising", "Opening", version = "v1")

  def spec = suite("Resume a rehearsal video")(
    test("ignore the first and last few seconds") {
      assertTrue(
        Playback.bookmark(3, 180).isEmpty,
        Playback.bookmark(134.7, 180).contains(134),
        Playback.bookmark(176, 180).isEmpty,
      )
    },
    test("a remade video starts over; a renamed one keeps its place") {
      assertTrue(
        Playback.key(video) != Playback.key(video.copy(version = "v2")),
        Playback.key(video) == Playback.key(video.copy(title = "Opening counts")),
      )
    },
    test("say where it resumes") {
      assertTrue(
        Playback.label(8) == "Resume at 0:08",
        Playback.label(134) == "Resume at 2:14",
        Playback.label(3665) == "Resume at 1:01:05",
      )
    },
  )
