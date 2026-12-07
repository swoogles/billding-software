package com.billding.dd.audio

import zio.*
import java.nio.file.{Files, Path, Paths}
import java.util.UUID
import scala.sys.process.*

/**
 * Audio processing service using FFmpeg.
 * 
 * Handles:
 * - Processing individual segments (noise reduction, silence trimming, normalization)
 * - Concatenating segments into "episode so far" files
 * - Converting WebM to MP3
 */
trait AudioProcessor:
  /** Process a raw segment: denoise, remove silence, normalize, convert to MP3 */
  def processSegment(rawPath: Path, outputPath: Path): Task[ProcessingResult]
  
  /** Concatenate multiple processed segments into a single MP3 */
  def concatenateSegments(segmentPaths: List[Path], outputPath: Path): Task[Path]
  
  /** Get duration of an audio file in seconds */
  def getDuration(path: Path): Task[Double]

/** ffmpeg or ffprobe exited with an error. `stderrTail` is its last lines of output. */
final case class FfmpegFailed(exitCode: Int, command: String, stderrTail: String)
    extends RuntimeException(s"exit code $exitCode from $command\n$stderrTail")

case class ProcessingResult(
  outputPath: Path,
  originalDuration: Double,
  processedDuration: Double,
  silenceRemoved: Double,
)

object AudioProcessor:
  val layer: ZLayer[AudioProcessorConfig, Nothing, AudioProcessor] = 
    ZLayer.fromFunction(AudioProcessorLive(_))

case class AudioProcessorConfig(
  ffmpegPath: String = "ffmpeg",
  ffprobePath: String = "ffprobe",
  // Noise reduction settings
  noiseFloorDb: Int = -25,                // afftdn noise floor in dB (more aggressive: -25)
  noiseReductionAmount: Double = 0.9,     // How much noise to reduce (0.0-1.0)
  // Noise gate settings
  gateThreshold: String = "-35dB",        // Gate opens above this level
  gateAttack: Double = 10.0,              // Gate attack in ms
  gateRelease: Double = 100.0,            // Gate release in ms  
  // Silence removal settings  
  silenceThreshold: String = "-40dB",     // Below this is considered silence (tighter)
  silenceMinDuration: Double = 0.3,       // Remove silence > 0.3 seconds
  // Speech-focused frequency band
  highpassFreq: Int = 100,                // Remove rumble below 100Hz (speech starts ~85Hz)
  lowpassFreq: Int = 8000,                // Remove above 8kHz (speech intelligibility < 8kHz)
  // Compression settings
  compressorThreshold: String = "-20dB",  // Start compressing above this
  compressorRatio: Int = 4,               // 4:1 compression ratio
  compressorAttack: Double = 5.0,         // Attack in ms
  compressorRelease: Double = 100.0,      // Release in ms
)

object AudioProcessorConfig:
  val layer: ZLayer[com.billding.dd.DdConfig, Nothing, AudioProcessorConfig] =
    ZLayer.fromFunction((config: com.billding.dd.DdConfig) => AudioProcessorConfig(ffmpegPath = config.ffmpegPath, ffprobePath = config.ffprobePath))

class AudioProcessorLive(config: AudioProcessorConfig) extends AudioProcessor:

  def processSegment(rawPath: Path, outputPath: Path): Task[ProcessingResult] =
    for
      originalDuration <- getDuration(rawPath)
      
      // Build the FFmpeg filter chain
      filterChain = buildFilterChain()
      
      // Run FFmpeg to process the segment
      _ <- runFfmpeg(
        "-i", rawPath.toString,
        "-af", filterChain,
        "-c:a", "libmp3lame",
        "-q:a", "2",  // High quality MP3 (VBR ~190kbps)
        "-y",  // Overwrite output
        outputPath.toString,
      )
      
      processedDuration <- getDuration(outputPath)
      silenceRemoved = originalDuration - processedDuration
    yield ProcessingResult(
      outputPath = outputPath,
      originalDuration = originalDuration,
      processedDuration = processedDuration,
      silenceRemoved = math.max(0, silenceRemoved),
    )

  def concatenateSegments(segmentPaths: List[Path], outputPath: Path): Task[Path] =
    if segmentPaths.isEmpty then
      ZIO.fail(new IllegalArgumentException("No segments to concatenate"))
    else if segmentPaths.length == 1 then
      // Single segment - just copy it
      ZIO.attempt {
        Files.copy(segmentPaths.head, outputPath, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
        outputPath
      }
    else
      for
        // Create a temporary concat list file
        concatFile <- ZIO.attempt {
          val tempFile = Files.createTempFile("concat_", ".txt")
          val content = segmentPaths.map(p => s"file '${p.toAbsolutePath}'").mkString("\n")
          Files.writeString(tempFile, content)
          tempFile
        }
        
        // Run FFmpeg concat
        _ <- runFfmpeg(
          "-f", "concat",
          "-safe", "0",
          "-i", concatFile.toString,
          "-c:a", "libmp3lame",
          "-q:a", "2",
          "-y",
          outputPath.toString,
        )
        
        // Cleanup temp file
        _ <- ZIO.attempt(Files.deleteIfExists(concatFile))
      yield outputPath

  def getDuration(path: Path): Task[Double] =
    run(config.ffprobePath, "-v", "error", "-show_entries", "format=duration",
      "-of", "default=noprint_wrappers=1:nokey=1", path.toString)
      .map(_.trim.toDoubleOption.getOrElse(0.0))

  private def buildFilterChain(): String =
    val filters = List(
      // === STAGE 1: Frequency isolation (remove non-speech frequencies) ===
      // High-pass: remove rumble below speech range
      s"highpass=f=${config.highpassFreq}:poles=2",
      
      // Low-pass: remove hiss above speech intelligibility range
      s"lowpass=f=${config.lowpassFreq}:poles=2",
      
      // === STAGE 2: Noise reduction ===
      // FFT-based noise reduction (more aggressive)
      s"afftdn=nf=${config.noiseFloorDb}:nr=${config.noiseReductionAmount}:nt=w",
      
      // === STAGE 3: Noise gate (cut signal when below threshold) ===
      s"agate=threshold=${config.gateThreshold}:attack=${config.gateAttack}:release=${config.gateRelease}:ratio=2",
      
      // === STAGE 4: Dynamics processing ===
      // Compression: bring up quiet speech, limit loud peaks
      s"acompressor=threshold=${config.compressorThreshold}:ratio=${config.compressorRatio}:attack=${config.compressorAttack}:release=${config.compressorRelease}:makeup=2",
      
      // === STAGE 5: Silence removal (trim dead air) ===
      // Remove leading silence
      s"silenceremove=start_periods=1:start_threshold=${config.silenceThreshold}:start_duration=${config.silenceMinDuration}",
      
      // Remove trailing silence  
      s"silenceremove=stop_periods=1:stop_threshold=${config.silenceThreshold}:stop_duration=${config.silenceMinDuration}",
      
      // Remove internal silence gaps (keeps flow tight)
      s"silenceremove=stop_periods=-1:stop_threshold=${config.silenceThreshold}:stop_duration=${config.silenceMinDuration}:window=0.1",
      
      // === STAGE 6: Final normalization ===
      // EBU R128 loudness normalization (broadcast standard)
      "loudnorm=I=-16:TP=-1.5:LRA=11",
    )
    filters.mkString(",")

  private def runFfmpeg(args: String*): Task[Unit] = run(config.ffmpegPath, args*).unit

  /** Runs an ffmpeg tool and returns its stdout. On failure, the error carries the last lines it
    * wrote to stderr, where ffmpeg and ffprobe explain themselves.
    */
  private def run(tool: String, args: String*): Task[String] =
    ZIO.attemptBlocking {
      val cmd    = tool +: args
      val stdout = new StringBuilder
      val stderr = scala.collection.mutable.Queue.empty[String]
      val exitCode = cmd.!(ProcessLogger(
        line => stdout.append(line).append('\n'),
        line => { stderr.enqueue(line); if stderr.size > 20 then stderr.dequeue() },
      ))
      if exitCode != 0 then throw FfmpegFailed(exitCode, cmd.mkString(" "), stderr.mkString("\n"))
      stdout.toString
    }
