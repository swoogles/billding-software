package com.billding.dance

import zio.test.*

object AudioSyncSpec extends ZIOSpecDefault:
  private val Rate = 8000

  /** A minute of "music": irregular drum hits over a quiet hum, so every bar sounds a bit different. */
  private val song: Array[Float] =
    val rnd = new scala.util.Random(7)
    val out = Array.tabulate(60 * Rate)(i => (0.05 * math.sin(2 * math.Pi * 220 * i / Rate)).toFloat)
    var t = 0
    while t < out.length do
      val len = Rate / 20
      val amp = 0.3 + 0.6 * rnd.nextDouble()
      (0 until math.min(len, out.length - t)).foreach(k => out(t + k) += (amp * rnd.nextGaussian() * math.exp(-k * 8.0 / len)).toFloat * 0.5f)
      t += Rate / 4 + rnd.nextInt(Rate / 3)
    out

  /** The song from `from` seconds, `length` long, after `silence` seconds of room noise: quieter, noisy, echoing. */
  private def recording(from: Double, length: Double, silence: Double = 0): Array[Float] =
    val rnd = new scala.util.Random(3)
    val lead = (silence * Rate).toInt
    val start = (from * Rate).toInt
    Array.tabulate(lead + (length * Rate).toInt) { i =>
      val j = start + i - lead
      def at(k: Int) = if i >= lead && k >= 0 && k < song.length then song(k) else 0f
      (0.4 * at(j) + 0.15 * at(j - Rate / 25) + 0.03 * rnd.nextGaussian()).toFloat
    }

  def spec = suite("Lining a recording up with the song")(
    test("finds where a recording starts in the song, to a few milliseconds") {
      val m = AudioSync.find(recording(23.37, 20), song, Rate)
      // Within 25 ms: under a video frame, and far below what anyone watching notices.
      assertTrue(m.exists(x => math.abs(x.offset - 23.37) < 0.025), m.exists(_.confidence >= AudioSync.Confident))
    },
    test("a recording whose music starts after a pause has a negative offset") {
      val m = AudioSync.find(recording(0, 15, silence = 4.25), song, Rate)
      assertTrue(m.exists(x => math.abs(x.offset + 4.25) < 0.015))
    },
    test("a muffled, quiet recording under loud footsteps still finds the song") {
      // The song through a pillow (averaged over half a millisecond), a fifth as loud, with stamps and
      // claps as loud as the music landing off its beat. The old single-envelope matcher missed this.
      val rnd = new scala.util.Random(5)
      val from = (31.5 * Rate).toInt
      val quiet = Array.tabulate(25 * Rate)(i => (0 until 4).map(k => song(from + i - k)).sum / 4 * 0.2)
      val stamps = new Array[Double](quiet.length)
      var t = rnd.nextInt(Rate)
      while t < stamps.length do
        (0 until math.min(Rate / 10, stamps.length - t)).foreach(k => stamps(t + k) += 0.2 * rnd.nextGaussian() * math.exp(-k * 30.0 / Rate))
        t += Rate / 3 + rnd.nextInt(Rate)
      val muffled = Array.tabulate(quiet.length)(i => (quiet(i) + stamps(i) + 0.01 * rnd.nextGaussian()).toFloat)
      val m = AudioSync.find(muffled, song, Rate)
      assertTrue(m.exists(x => math.abs(x.offset - 31.5) < 0.03))
    },
    test("a recording of something else, or too short, isn't matched") {
      val rnd = new scala.util.Random(11)
      val other = Array.fill(20 * Rate)((0.2 * rnd.nextGaussian()).toFloat)
      assertTrue(AudioSync.find(other, song, Rate).isEmpty, AudioSync.find(recording(5, 1), song, Rate).isEmpty)
    },
  )
