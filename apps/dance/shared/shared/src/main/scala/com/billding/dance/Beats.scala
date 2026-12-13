package com.billding.dance

/** Finds a song's tempo and where its beats land, so nobody has to type them in: an onset-strength
  * envelope, the tempo by autocorrelation (gently preferring the 70–180 BPM a dancer counts in),
  * then the exact period and beat position by comb filtering. The same method measured Uprising's
  * grid (dance-formations/beats.py). A medley that changes tempo gets one compromise grid.
  */
object Beats:
  final case class Grid(bpm: Double, firstBeat: Double)

  private val Fps = 100

  /** `samples` are mono, -1 to 1, at `rate` per second; None for anything too short to count. */
  def find(samples: Array[Float], rate: Int): Option[Grid] =
    val hop = rate / Fps
    val flux = onsets(samples, hop)
    val n = flux.length
    if hop < 1 || n < 10 * Fps then None
    else
      val mean = flux.sum / n
      val o = flux.map(_ - mean)
      def bpmOf(period: Double) = 60.0 * Fps / period
      val lags = math.ceil(60.0 * Fps / 180).toInt to (60.0 * Fps / 70).toInt
      def bestLag(from: Int, until: Int): Int = lags.maxBy { l =>
        var r = 0.0; var i = from
        while i < until - l do { r += o(i) * o(i + l); i += 2 }
        r * math.exp(-0.5 * math.pow(math.log(bpmOf(l) / 120) / math.log(2), 2))
      }
      def at(t: Double): Double = { val k = t.toInt; val f = t - k; flux(k) * (1 - f) + flux(k + 1) * f }
      def comb(period: Double, phase: Double, from: Double = 0, until: Double = n - 1): Double =
        var s = 0.0; var t = from + phase
        while t < until do { s += at(t); t += period }
        s
      def refine(lag: Double, from: Double, until: Double): (Double, Double) =
        (for d <- -20 to 20; p = lag + d / 20.0; x <- 0 until 24 yield (p, x * p / 24)).maxBy((p, ph) => comb(p, ph, from, until))
      val whole = refine(bestLag(0, n), 0, n - 1)._1
      // Each 30 s stretch on its own, then the middle beat length: the song's tempo when it holds
      // steady, a compromise when a medley changes it.
      val window = 30 * Fps
      val stretches = (0 to math.max(0, n - window) by window / 2).map(w => refine(bestLag(w, math.min(n, w + window)), w, math.min(n - 1, w + window))._1)
      val middle = stretches.sorted.apply(stretches.size / 2)
      val period = if math.abs(middle / whole - 1) < 0.02 then whole else middle
      val phase = (0 until 48).map(_ * period / 48).maxBy(ph => comb(period, ph))
      val bpm = math.round(bpmOf(period) * 10) / 10.0
      Some(Grid(bpm, math.round(phase / Fps * 1000) / 1000.0)).filter(_ => bpm >= 40 && bpm <= 250)

  /** How sharply the sound rises in each 1/100 s: loudness and brightness, rises only. */
  private def onsets(samples: Array[Float], hop: Int): Array[Double] =
    val frames = if hop < 1 then 0 else (samples.length - hop) / hop
    val out = new Array[Double](math.max(frames, 0))
    var prevLo = 0.0; var prevHi = 0.0
    var f = 0
    while f < frames do
      val start = f * hop
      var lo = 0.0; var hi = 0.0; var k = 0
      while k < hop do
        val x = samples(start + k) * 32768.0
        lo += math.abs(x)
        if k > 0 then hi += math.abs(x - samples(start + k - 1) * 32768.0)
        k += 1
      val l = math.log1p(lo / hop); val h = math.log1p(hi / hop)
      out(f) = if f == 0 then 0 else math.max(0, l - prevLo) + math.max(0, h - prevHi)
      prevLo = l; prevHi = h
      f += 1
    out
