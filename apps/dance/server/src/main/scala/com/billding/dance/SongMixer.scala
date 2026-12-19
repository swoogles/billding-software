package com.billding.dance

import zio.*

import java.io.ByteArrayOutputStream
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*

/** Turns a phone's rehearsal recording into the video dancers download: its sound lined up with
  * the piece's song (AudioSync) and replaced by the clean song, as a 720p H.264 MP4 that every
  * phone plays and that starts before it's all loaded, plus a poster frame. With no song, or no
  * sign of the song in the recording, it keeps the recording's own sound.
  */
final class SongMixer(ffmpeg: String = "ffmpeg"):
  import SongMixer.*

  /** What happened: where the song lined up, if it did. */
  def make(recording: Path, song: Option[Path], video: Path, poster: Path): Task[Option[AudioSync.Match]] =
    for
      found <- song.fold(ZIO.none)(s => lineUp(recording, s))
      _     <- run("mix", mixArgs(recording, song.filter(_ => found.nonEmpty), found.map(_.offset), video))
      _     <- run("poster", List("-y", "-v", "error", "-ss", "1", "-i", video.toString, "-frames:v", "1",
                 "-vf", "scale=480:-2", poster.toString))
                 .orElse(run("poster", List("-y", "-v", "error", "-i", video.toString, "-frames:v", "1", "-vf", "scale=480:-2", poster.toString)))
    yield found

  /** Where the recording's music sits in the song; None if the recording has no sound or no song in it. */
  def lineUp(recording: Path, song: Path): Task[Option[AudioSync.Match]] =
    for
      r <- samples(recording)
      s <- samples(song)
    yield AudioSync.find(r, s, Rate)

  /** Mono at 8 kHz; empty if it has no sound. */
  def samples(file: Path): Task[Array[Float]] =
    capture(List("-v", "error", "-i", file.toString, "-vn", "-ac", "1", "-ar", Rate.toString, "-f", "f32le", "-")).map { bytes =>
      val buf = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN).asFloatBuffer()
      val out = new Array[Float](buf.remaining())
      buf.get(out)
      out
    }.orElseSucceed(Array.emptyFloatArray)

  private def run(stage: String, args: List[String]): Task[Unit] =
    ZIO.attemptBlockingInterrupt {
      val log = Files.createTempFile("ffmpeg", ".log")
      try
        val p = ProcessBuilder((ffmpeg :: args).asJava).redirectErrorStream(true).redirectOutput(log.toFile).start()
        if !p.waitFor(60, TimeUnit.MINUTES) then { p.destroyForcibly(); throw Failed(stage, "took over an hour") }
        if p.exitValue() != 0 then throw Failed(stage, Files.readString(log).linesIterator.toList.takeRight(3).mkString(" | "))
      finally Files.deleteIfExists(log): Unit
    }

  private def capture(args: List[String]): Task[Array[Byte]] =
    ZIO.attemptBlockingInterrupt {
      val p = ProcessBuilder((ffmpeg :: args).asJava).redirectError(ProcessBuilder.Redirect.DISCARD).start()
      val out = ByteArrayOutputStream()
      p.getInputStream.transferTo(out)
      if !p.waitFor(10, TimeUnit.MINUTES) then { p.destroyForcibly(); throw Failed("samples", "took too long") }
      if p.exitValue() != 0 then throw Failed("samples", s"exit ${p.exitValue()}")
      out.toByteArray
    }

object SongMixer:
  val Rate = 8000

  final case class Failed(stage: String, detail: String) extends Exception(s"ffmpeg failed at $stage: $detail")

  /** The shorter side at most 720 pixels (phones film upright), at most 30 frames a second. */
  private val Scale = "scale='if(gt(iw,ih),-2,min(720,iw))':'if(gt(iw,ih),min(720,ih),-2)',fps='min(30,source_fps)'"

  def mixArgs(recording: Path, song: Option[Path], offset: Option[Double], out: Path): List[String] =
    val inputs = List("-y", "-v", "error", "-i", recording.toString) ++ song.toList.flatMap(s => List("-i", s.toString))
    val video = List("-map", "0:v:0", "-vf", Scale, "-c:v", "libx264", "-preset", "veryfast", "-crf", "26", "-pix_fmt", "yuv420p")
    val audio = (song, offset) match
      case (Some(_), Some(o)) =>
        // The song's time `o` belongs at the video's start: trim that much off, or wait that long.
        val place = if o >= 0 then f"atrim=start=$o%.3f,asetpts=PTS-STARTPTS" else f"adelay=${-o * 1000}%.0f:all=1"
        List("-filter_complex", s"[1:a]$place,apad[song]", "-map", "[song]", "-shortest")
      case _ => List("-map", "0:a:0?")
    inputs ++ video ++ audio ++ List("-c:a", "aac", "-b:a", "128k", "-movflags", "+faststart", out.toString)
