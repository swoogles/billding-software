package com.billding.dd.audio

import com.billding.dd.{DistributedDiscussionApp, TestDiscussion}
import com.billding.dd.db.*
import com.billding.platform.hosting.{Command, FileStore}
import com.billding.platform.testkit.TestDatabase
import zio.*
import zio.test.*

import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.UUID

/** Recordings cleaned up and joined with the real ffmpeg: made-up tones, never anyone's voice. */
object EpisodeSpec extends ZIOSpecDefault:
  private val folder = ZIO.attemptBlocking(Files.createTempDirectory("dd-episode"))

  private def tone(hertz: Int, seconds: Int, kind: String): Task[Array[Byte]] =
    folder.map(_.resolve(s"tone.$kind")).flatMap(at =>
      Command.run(List("ffmpeg", "-v", "error", "-f", "lavfi", "-i", s"sine=frequency=$hertz:duration=$seconds", "-c:a", if kind == "mp4" then "aac" else "libopus", at.toString), 20.seconds)
        *> ZIO.attemptBlocking(Files.readAllBytes(at)))

  private final case class Desk(d: TestDiscussion, dir: Path, files: FileStore, segments: SegmentRepo, episodes: EpisodeService):
    def sent(bytes: Array[Byte], kind: String, state: String = "waiting"): Task[UUID] =
      val id = UUID.randomUUID()
      val key = s"${d.id}/$id.$kind"
      files.put(key, bytes, "").when(bytes.nonEmpty) *> segments.create(SegmentRow(id, d.id, d.ann, 9, key, Instant.now(), state)).as(id)
    def seconds(key: String): Task[Double] = AudioProcessorLive(AudioProcessorConfig()).getDuration(dir.resolve(key))

  private val desk =
    for
      d   <- TestDiscussion.make
      dir <- folder
      one <- Semaphore.make(1)
      files    = FileStore.folder(dir)
      segments = SegmentRepoLive(d.ds)
    yield Desk(d, dir, files, segments, EpisodeServiceLive(AudioProcessorLive(AudioProcessorConfig()), segments, files, one))

  def spec = suite("The episode so far")(
    test("recordings waiting from either version are cleaned up and joined; a bad one stands as it is") {
      ZIO.scoped(desk.flatMap { k =>
        for
          first   <- tone(330, 2, "webm").flatMap(k.sent(_, "webm"))
          bad     <- k.sent("not a recording".getBytes, "webm")
          missing <- k.sent(Array.empty, "webm")
          second  <- tone(440, 3, "mp4").flatMap(k.sent(_, "mp4"))
          _       <- k.episodes.catchUp
          rows    <- k.segments.findByDiscussion(k.d.id).map(_.map(s => s.id -> s).toMap)
          whole   <- k.seconds(AudioKeys.draft(k.d.id))
          before  <- ZIO.attemptBlocking(Files.getLastModifiedTime(k.dir.resolve(AudioKeys.draft(k.d.id))))
          _       <- k.episodes.process(first)
          after   <- ZIO.attemptBlocking(Files.getLastModifiedTime(k.dir.resolve(AudioKeys.draft(k.d.id))))
        yield assertTrue(
          List(first, second, bad, missing).map(rows(_).state) == List("ready", "ready", "raw", "raw"),
          rows(first).durationSeconds > 1.5, rows(first).durationSeconds < 2.5, rows(bad).durationSeconds == 9.0,
          math.abs(whole - rows(first).durationSeconds - rows(second).durationSeconds) < 0.3,
          before == after,
        )
      })
    },
    test("what's on the volume goes to the bucket once, and stays on the volume") {
      ZIO.scoped(desk.flatMap { k =>
        for
          id     <- k.sent("a recording".getBytes, "webm", "ready")
          _      <- k.files.put(AudioKeys.processed(k.d.id, id), "clean".getBytes, "")
          _      <- k.files.put(AudioKeys.draft(k.d.id), "episode".getBytes, "")
          bucket <- folder.map(FileStore.folder)
          _      <- DistributedDiscussionApp.moveRecordings(k.segments, k.files, bucket)
          keys    = List(AudioKeys.raw(k.d.id, id), AudioKeys.processed(k.d.id, id), AudioKeys.draft(k.d.id))
          there  <- ZIO.foreach(keys)(bucket.get).map(_.flatten.map(String(_)))
          still  <- ZIO.foreach(keys)(k.files.has)
          _      <- bucket.put(keys.last, "a newer episode".getBytes, "")
          _      <- DistributedDiscussionApp.moveRecordings(k.segments, k.files, bucket)
          kept   <- bucket.get(keys.last).map(_.map(String(_)))
        yield assertTrue(there == List("a recording", "clean", "episode"), still.forall(identity), kept.contains("a newer episode"))
      })
    },
  ) @@ (if TestDatabase.available then TestAspect.identity else TestAspect.ignore) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom
