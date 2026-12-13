package com.billding.dance

import zio.test.*

object PlaybackSpec extends ZIOSpecDefault:
  private val video = Video("a", "uprising", "Opening", "example0001", 75)

  def spec = suite("Resume a rehearsal video")(
    test("ignore the first and last few seconds and respect the leader's start") {
      assertTrue(
        Playback.bookmark(video, 10, 180).isEmpty,
        Playback.bookmark(video, 79, 180).isEmpty,
        Playback.bookmark(video, 134.7, 180).contains(134),
        Playback.bookmark(video, 175, 180).isEmpty,
        Playback.bookmark(video, 180, 180).isEmpty,
      )
    },
    test("replacing a clip or changing its start gives it a fresh position") {
      assertTrue(
        Playback.key(video) != Playback.key(video.copy(youtube = "example0002")),
        Playback.key(video) != Playback.key(video.copy(startSeconds = 0)),
        Playback.key(video) == Playback.key(video.copy(title = "Opening counts")),
        YouTube.watchUrl(video).endsWith("&t=75s"),
      )
    },
    test("the label shows minutes and seconds, with hours only when needed") {
      assertTrue(
        Playback.label(8) == "Resume at 0:08",
        Playback.label(134) == "Resume at 2:14",
        Playback.label(3665) == "Resume at 1:01:05",
      )
    },
  )
