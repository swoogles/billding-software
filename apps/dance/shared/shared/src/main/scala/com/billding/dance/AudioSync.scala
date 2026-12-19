package com.billding.dance

/** Where a recording's music sits in the piece's song, so a video can carry the clean song in step
  * with the dancing. Phone recordings are muffled and full of feet, voices and counting, so it
  * listens two ways and cross-correlates each with an FFT:
  *   - onsets in 24 frequency bands, each band weighed alike, so a loud thump in one band can't
  *     drown the music's beats in the others;
  *   - chroma, which notes are sounding: pitch survives a muffled microphone.
  * The onsets' peak, refined between frames, is the offset. A strong onset peak is enough; a weaker
  * one counts when chroma puts the song in the same place.
  */
object AudioSync:
  /** `offset`: the song's time when the recording is at 0 (negative if the music starts later in
    * the recording). `confidence`: how far the peak stands above the rest, in standard deviations.
    */
  final case class Match(offset: Double, confidence: Double)

  /** Bumped when matching improves: videos an older version couldn't match are tried again. */
  val Version = 2

  /** An onset peak this strong stands alone. Recordings without the song score about 3 to 5. */
  val Confident = 8.0
  /** Weaker, but enough when both ways agree to within `Agree` seconds. */
  val Supported = 6.0
  val Agree = 0.1

  private val Fps = 100

  /** Both mono, -1 to 1, at `rate`; None if either is too short or the song isn't in the recording. */
  def find(recording: Array[Float], song: Array[Float], rate: Int): Option[Match] =
    val hop = rate / Fps
    if hop < 1 || recording.length < 3 * rate || song.length < 3 * rate then None
    else
      peak(bandOnsets(recording, rate), bandOnsets(song, rate)).flatMap { beats =>
        if beats.confidence >= Confident then Some(beats)
        else Option.when(beats.confidence >= Supported &&
          peak(chroma(recording, rate), chroma(song, rate)).exists(c =>
            c.confidence >= Supported && math.abs(c.offset - beats.offset) <= Agree))(beats)
      }

  /** Where the recording best lines up in the song, and how sure: features are per-frame rows. */
  private def peak(r: Array[Array[Double]], s: Array[Array[Double]]): Option[Match] =
    if r.length < 3 * Fps || s.length < 3 * Fps then None
    else
      val n = Integer.highestOneBit(r.length + s.length) * 2
      val dims = r.head.length
      // corr(lag) = Σ_d Σ_i s(i + lag, d) · r(i, d): the song frame lined up with the recording's start.
      val pr = new Array[Double](n); val pi = new Array[Double](n)
      for d <- 0 until dims do
        val (sr, si) = fft(column(s, d, n), new Array[Double](n))
        val (rr, ri) = fft(column(r, d, n), new Array[Double](n))
        var k = 0
        while k < n do
          pr(k) += sr(k) * rr(k) + si(k) * ri(k)
          pi(k) += si(k) * rr(k) - sr(k) * ri(k)
          k += 1
      val (corr, _) = fft(pr, pi.map(-_)) // inverse by conjugation; the scale doesn't matter
      // Lags from -(recording) to +(song), wrapped around the end of the array.
      val lags = (-(r.length - 1) until s.length).toArray
      def at(lag: Int) = corr(if lag < 0 then n + lag else lag)
      val values = lags.map(at)
      val best = values.indices.maxBy(values)
      val mean = values.sum / values.length
      val sd = math.sqrt(values.map(v => (v - mean) * (v - mean)).sum / values.length)
      Option.when(sd > 0) {
        val lag = lags(best)
        // A parabola through the peak and its neighbours puts it between frames.
        val (a, b, c) = (at(lag - 1), at(lag), at(lag + 1))
        val shift = if a - 2 * b + c == 0 then 0.0 else math.max(-0.5, math.min(0.5, 0.5 * (a - c) / (a - 2 * b + c)))
        Match(math.round((lag + shift) / Fps * 1000) / 1000.0, (values(best) - mean) / sd)
      }

  private def column(rows: Array[Array[Double]], d: Int, n: Int): Array[Double] =
    val out = new Array[Double](n)
    var i = 0
    while i < rows.length do { out(i) = rows(i)(d); i += 1 }
    val mean = rows.length match { case 0 => 0.0; case len => (0 until len).map(out(_)).sum / len }
    i = 0
    while i < rows.length do { out(i) -= mean; i += 1 }
    out

  /** Each frame's magnitude spectrum (`size` samples, `Fps` frames a second), reduced by `f` as it
    * goes, so a whole song's spectra are never held at once.
    */
  private def spectra(x: Array[Float], rate: Int, size: Int)(f: Array[Double] => Array[Double]): Array[Array[Double]] =
    val hop = rate / Fps
    val frames = math.max(0, (x.length - size) / hop)
    val window = Array.tabulate(size)(i => 0.5 - 0.5 * math.cos(2 * math.Pi * i / (size - 1)))
    Array.tabulate(frames) { i =>
      val re = Array.tabulate(size)(j => x(i * hop + j) * window(j)); val im = new Array[Double](size)
      fft(re, im)
      f(Array.tabulate(size / 2 + 1)(k => math.hypot(re(k), im(k))))
    }

  /** Rises in loudness in 24 bands from 60 Hz to 3.8 kHz, each band scaled to the same spread. */
  private def bandOnsets(x: Array[Float], rate: Int): Array[Array[Double]] =
    val size = 512
    val edges = Array.tabulate(25)(i => 60 * math.pow(3800.0 / 60, i / 24.0))
    val bandOf = Array.tabulate(size / 2 + 1)(k => edges.lastIndexWhere(_ <= k.toDouble * rate / size)).map(b => if b >= 24 then -1 else b)
    val loud = spectra(x, rate, size) { spec =>
      val b = new Array[Double](24)
      for k <- spec.indices if bandOf(k) >= 0 do b(bandOf(k)) += spec(k)
      b.map(v => math.log1p(1000 * v))
    }
    val rises = loud.indices.map(f => if f == 0 then new Array[Double](24) else Array.tabulate(24)(b => math.max(0, loud(f)(b) - loud(f - 1)(b)))).toArray
    standardised(rises)

  /** How strongly each of the 12 notes sounds, from 80 Hz to 2 kHz, as a share of all of them. */
  private def chroma(x: Array[Float], rate: Int): Array[Array[Double]] =
    val size = 2048
    val noteOf = Array.tabulate(size / 2 + 1) { k =>
      val hz = k.toDouble * rate / size
      if hz <= 80 || hz >= 2000 then -1 else (((math.round(12 * math.log(hz / 440) / math.log(2)) % 12) + 12) % 12).toInt
    }
    standardised(spectra(x, rate, size) { spec =>
      val c = new Array[Double](12)
      for k <- spec.indices if noteOf(k) >= 0 do c(noteOf(k)) += spec(k)
      val total = c.sum + 1e-9
      c.map(v => math.log1p(100 * v / total))
    })

  /** Each column to mean 0 and spread 1, so no band or note outweighs the rest. */
  private def standardised(rows: Array[Array[Double]]): Array[Array[Double]] =
    if rows.isEmpty then rows
    else
      val dims = rows.head.length
      val mean = Array.tabulate(dims)(d => rows.map(_(d)).sum / rows.length)
      val sd = Array.tabulate(dims)(d => math.sqrt(rows.map(r => (r(d) - mean(d)) * (r(d) - mean(d))).sum / rows.length) + 1e-9)
      rows.map(r => Array.tabulate(dims)(d => (r(d) - mean(d)) / sd(d)))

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
