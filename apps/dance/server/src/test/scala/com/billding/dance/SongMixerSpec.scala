package com.billding.dance

import zio.*
import zio.test.*

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

object SongMixerSpec extends ZIOSpecDefault:
  private val ffmpegHere = scala.util.Try(ProcessBuilder("ffmpeg", "-version").start().waitFor() == 0).getOrElse(false)
  private val withFfmpeg = if ffmpegHere then TestAspect.identity else TestAspect.ignore

  private val Rate = 8000

  /** 40 seconds of irregular drum hits over a hum, as a WAV. */
  private def song(to: Path): Path =
    val rnd = new scala.util.Random(7)
    val out = Array.tabulate(40 * Rate)(i => (0.05 * math.sin(2 * math.Pi * 220 * i / Rate)).toFloat)
    var t = 0
    while t < out.length do
      val len = Rate / 20
      val amp = 0.3 + 0.6 * rnd.nextDouble()
      (0 until math.min(len, out.length - t)).foreach(k => out(t + k) += (amp * rnd.nextGaussian() * math.exp(-k * 8.0 / len)).toFloat * 0.5f)
      t += Rate / 4 + rnd.nextInt(Rate / 3)
    val raw = to.resolveSibling("song.f32")
    val buf = ByteBuffer.allocate(out.length * 4).order(ByteOrder.LITTLE_ENDIAN)
    out.foreach(buf.putFloat)
    Files.write(raw, buf.array())
    ffmpeg("-f", "f32le", "-ar", Rate.toString, "-ac", "1", "-i", raw.toString, to.toString)
    to

  private def ffmpeg(args: String*): Unit =
    val p = ProcessBuilder(("ffmpeg" :: "-y" :: "-v" :: "error" :: args.toList).asJava).inheritIO().start()
    if p.waitFor() != 0 then throw IllegalStateException(s"ffmpeg ${args.mkString(" ")}")

  private def probe(file: Path): String =
    val p = ProcessBuilder("ffprobe", "-v", "error", "-show_entries", "stream=codec_type,codec_name,width,height",
      "-of", "csv=p=0", file.toString).start()
    val out = String(p.getInputStream.readAllBytes())
    p.waitFor()
    out

  /** A phone filming `pause` seconds of chatter, then the song from `from`, in a noisy room. */
  private def check(from: Double, pause: Double, size: String, expect: String) =
    ZIO.attemptBlocking {
      val dir = Files.createTempDirectory("mixer")
      val s = song(dir.resolve("song.wav"))
      val rec = dir.resolve("rec.mov")
      ffmpeg("-i", s.toString, "-f", "lavfi", "-t", "21.5", "-i", s"testsrc2=size=$size:rate=30",
        "-filter_complex",
        s"[0:a]aresample=48000,atrim=start=$from,asetpts=PTS-STARTPTS,volume=0.4,aecho=0.8:0.6:50:0.3[m];" +
        s"aevalsrc=0:d=$pause:s=48000[gap];[gap][m]concat=n=2:v=0:a=1[late];" +
        "anoisesrc=d=21.5:color=pink:amplitude=0.04:seed=3:sample_rate=48000[noise];" +
        "[late][noise]amix=inputs=2:duration=longest:normalize=0[a]",
        "-map", "1:v", "-map", "[a]", "-t", "21.5", "-c:v", "libx264", "-preset", "ultrafast", "-c:a", "aac", rec.toString)
      (dir, s, rec)
    }.flatMap { (dir, s, rec) =>
      val mixer = SongMixer()
      val video = dir.resolve("video.mp4")
      val poster = dir.resolve("poster.jpg")
      val offset = from - pause
      for
        found <- mixer.make(rec, Some(s), video, poster)
        again <- mixer.lineUp(video, s)
      yield assertTrue(
        found.exists(m => math.abs(m.offset - offset) < 0.02),
        // The result carries the song itself, in the same place, far more clearly than the recording did.
        again.exists(m => math.abs(m.offset - offset) < 0.02 && m.confidence > found.get.confidence),
        probe(video).contains(expect), probe(video).contains("aac,audio"),
        Files.size(poster) > 0,
      )
    }

  def spec = suite("Putting the clean song over a recording")(
    test("a noisy upright recording gets the song in step, as 720p H.264 with a poster") {
      check(from = 12.4, pause = 1.5, size = "1080x1920", expect = "h264,video,720,1280")
    },
    test("a recording whose music starts after a pause gets the song after the same pause") {
      check(from = 0, pause = 3.0, size = "1280x720", expect = "h264,video,1280,720")
    },
    test("with no song, or a recording without it, the video keeps its own sound") {
      ZIO.attemptBlocking {
        val dir = Files.createTempDirectory("mixer")
        val s = song(dir.resolve("song.wav"))
        val rec = dir.resolve("rec.mp4")
        ffmpeg("-f", "lavfi", "-t", "8", "-i", "sine=frequency=440", "-f", "lavfi", "-t", "8", "-i", "testsrc2=size=640x360:rate=25",
          "-map", "1:v", "-map", "0:a", "-c:v", "libx264", "-preset", "ultrafast", "-c:a", "aac", rec.toString)
        (dir, s, rec)
      }.flatMap { (dir, s, rec) =>
        val mixer = SongMixer()
        for
          other  <- mixer.make(rec, Some(s), dir.resolve("a.mp4"), dir.resolve("a.jpg"))
          noSong <- mixer.make(rec, None, dir.resolve("b.mp4"), dir.resolve("b.jpg"))
        yield assertTrue(other.isEmpty, noSong.isEmpty, probe(dir.resolve("a.mp4")).contains("aac,audio"),
          probe(dir.resolve("b.mp4")).contains("h264,video,640,360"))
      }
    },
  ) @@ withFfmpeg @@ TestAspect.sequential
