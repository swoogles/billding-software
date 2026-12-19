package com.billding.dance

/** Where a recording's music sits in the piece's song, so a video can play muted while the song
  * plays from the phone in step with it. Both are reduced to onset envelopes (Beats.onsets, 100 per
  * second) and cross-correlated with an FFT; the peak, refined between frames, is the offset.
  */
object AudioSync:
  /** `offset`: the song's time when the recording is at 0 (negative if the music starts later in
    * the recording). `confidence`: how far the peak stands above the rest, in standard deviations.
    */
  final case class Match(offset: Double, confidence: Double)

  /** Below this the peak could be chance, so the leader is asked to set it by hand. */
  val Confident = 8.0

  /** Both mono, -1 to 1, at `rate`; None if either is too short or the song isn't in the recording. */
  def find(recording: Array[Float], song: Array[Float], rate: Int): Option[Match] =
    val hop = rate / Beats.Fps
    if hop < 1 then None
    else
      val r = centred(Beats.onsets(recording, hop))
      val s = centred(Beats.onsets(song, hop))
      if r.length < 3 * Beats.Fps || s.length < 3 * Beats.Fps then None
      else
        val n = Integer.highestOneBit(r.length + s.length) * 2
        // corr(lag) = Σ s(i + lag) · r(i): the song frame lined up with the recording's start.
        val (sr, si) = fft(padded(s, n), new Array[Double](n))
        val (rr, ri) = fft(padded(r, n), new Array[Double](n))
        val pr = Array.tabulate(n)(k => sr(k) * rr(k) + si(k) * ri(k))
        val pi = Array.tabulate(n)(k => si(k) * rr(k) - sr(k) * ri(k))
        val (corr, _) = fft(pr, pi.map(-_)) // inverse by conjugation; the scale doesn't matter
        // Lags from -(recording) to +(song), wrapped around the end of the array.
        val lags = (-(r.length - 1) until s.length).toArray
        def at(lag: Int) = corr(if lag < 0 then n + lag else lag)
        val values = lags.map(at)
        val best = values.indices.maxBy(values)
        val mean = values.sum / values.length
        val sd = math.sqrt(values.map(v => (v - mean) * (v - mean)).sum / values.length)
        if sd == 0 then None
        else
          val lag = lags(best)
          // A parabola through the peak and its neighbours puts it between frames.
          val (a, b, c) = (at(lag - 1), at(lag), at(lag + 1))
          val shift = if a - 2 * b + c == 0 then 0.0 else math.max(-0.5, math.min(0.5, 0.5 * (a - c) / (a - 2 * b + c)))
          val offset = (lag + shift) / Beats.Fps
          Some(Match(math.round(offset * 1000) / 1000.0, (values(best) - mean) / sd))
          .filter(_.confidence >= Confident)

  private def centred(xs: Array[Double]): Array[Double] =
    val mean = if xs.isEmpty then 0.0 else xs.sum / xs.length
    xs.map(_ - mean)

  private def padded(xs: Array[Double], n: Int): Array[Double] =
    val out = new Array[Double](n)
    System.arraycopy(xs, 0, out, 0, math.min(xs.length, n))
    out

  /** In-place iterative radix-2 FFT of (re, im); `n` must be a power of two. */
  private def fft(re: Array[Double], im: Array[Double]): (Array[Double], Array[Double]) =
    val n = re.length
    var j = 0
    for i <- 1 until n do
      var bit = n >> 1
      while (j & bit) != 0 do { j ^= bit; bit >>= 1 }
      j ^= bit
      if i < j then
        val tr = re(i); re(i) = re(j); re(j) = tr
        val ti = im(i); im(i) = im(j); im(j) = ti
    var len = 2
    while len <= n do
      val ang = -2 * math.Pi / len
      val (wr, wi) = (math.cos(ang), math.sin(ang))
      var i = 0
      while i < n do
        var cr = 1.0; var ci = 0.0
        var k = 0
        while k < len / 2 do
          val (a, b) = (i + k, i + k + len / 2)
          val xr = re(b) * cr - im(b) * ci
          val xi = re(b) * ci + im(b) * cr
          re(b) = re(a) - xr; im(b) = im(a) - xi
          re(a) += xr; im(a) += xi
          val ncr = cr * wr - ci * wi
          ci = cr * wi + ci * wr; cr = ncr
          k += 1
        i += len
      len <<= 1
    (re, im)
