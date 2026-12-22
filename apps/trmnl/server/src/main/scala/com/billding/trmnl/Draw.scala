package com.billding.trmnl

import com.billding.platform.text.*
import java.awt.{Color, Font, Graphics2D, RenderingHints}
import java.awt.image.BufferedImage
import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import javax.imageio.ImageIO
import scala.util.Try

/** What a screen shows, gathered from the other apps before drawing (so drawing is pure). */
object Content:
  final case class Lunch(day: String, items: List[String], noSchool: Boolean, note: Option[String])
  final case class Bus(from: String, to: String, trips: List[(String, Int)])
  object Bus:
    /** A stop's name for the screen, without the timetable's notes: "4-way (To Mountain)" is "4-way". */
    def short(stop: String): String = stop.replaceAll("\\s*\\([^)]*\\)", "").trim
  final case class Dance(next: Option[(String, String, String)], show: Option[(String, Long)])
  final case class Groceries(sections: List[(String, List[String])]):
    def count: Int = sections.map(_._2.size).sum
  enum Fun:
    case Saying(text: String, by: String, date: String)
    case Recipe(title: String, ingredients: List[String])
    case Nothing
  /** The coming days that have something on them: each day's label, then (time, title) per event. */
  final case class Calendar(days: List[(String, List[(String, String)])])
  /** `calendar` is None when no calendar is connected (the glance keeps its four squares). */
  final case class Glance(date: String, lunch: Option[Lunch], bus: List[Bus], dance: Dance, groceries: Option[Groceries], calendar: Option[Calendar] = None)

/** Draws screens for the TRMNL OG: 800x480, black and white (1-bit PNG works on every firmware and
  * stays far under the device's 90 KB limit). Text is Liberation Sans, which ships inside PDFBox,
  * so it looks the same on a laptop and on Fly.
  */
object Draw:
  // Drawing needs no screen. Without this, macOS's AWT waits for a window-system session and
  // hangs the JVM (tests and local runs); Linux in production is headless already.
  System.setProperty("java.awt.headless", "true")

  val Width  = 800
  val Height = 480
  private val Margin = 24
  private val BarHeight = 56

  private lazy val baseFont: Font =
    val in = getClass.getResourceAsStream("/org/apache/pdfbox/resources/ttf/LiberationSans-Regular.ttf")
    try Font.createFont(Font.TRUETYPE_FONT, in) finally in.close()

  private def font(size: Float, bold: Boolean = false): Font =
    baseFont.deriveFont(if bold then Font.BOLD else Font.PLAIN, size)

  /** The size of the display being drawn for. Screens are laid out for 800x480; on another size
    * (the TRMNL X's 1872x1404) the same layout is scaled up as vectors, so text stays sharp, and
    * centred with white bars where the shape differs.
    */
  private val target = scala.util.DynamicVariable[(Int, Int)]((Width, Height))

  /** Draws `picture` (one of the screens below) for a display of this size. */
  def sized[A](size: Option[(Int, Int)])(picture: => A): A =
    target.withValue(size.getOrElse((Width, Height)))(picture)

  /** A white canvas and its pen (black, no anti-aliasing: there are no grays to blend into). */
  private def canvas(): (BufferedImage, Graphics2D) =
    val (w, h) = target.value
    val img = BufferedImage(w, h, BufferedImage.TYPE_BYTE_BINARY)
    val g = img.createGraphics()
    g.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_OFF)
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_OFF)
    g.setRenderingHint(RenderingHints.KEY_FRACTIONALMETRICS, RenderingHints.VALUE_FRACTIONALMETRICS_ON)
    g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_NEAREST_NEIGHBOR)
    g.setColor(Color.WHITE)
    g.fillRect(0, 0, w, h)
    g.setColor(Color.BLACK)
    if (w, h) != (Width, Height) then
      val scale = math.min(w.toDouble / Width, h.toDouble / Height)
      g.translate((w - Width * scale) / 2, (h - Height * scale) / 2)
      g.scale(scale, scale)
    (img, g)

  def png(img: BufferedImage): Array[Byte] =
    val out = ByteArrayOutputStream()
    ImageIO.write(img, "png", out)
    out.toByteArray

  // ---- Text --------------------------------------------------------------------------------

  /** Words onto lines no wider than `width`, breaking a word only when it alone is too wide. */
  private[trmnl] def wrap(g: Graphics2D, text: String, f: Font, width: Int): List[String] =
    val fm = g.getFontMetrics(f)
    def fits(s: String) = fm.stringWidth(s) <= width
    def split(word: String): List[String] =
      if fits(word) || word.length <= 1 then List(word)
      else
        val n = (1 to word.length).takeWhile(i => fits(word.take(i))).lastOption.getOrElse(1)
        word.take(n) :: split(word.drop(n))
    text.split("\n", -1).toList.flatMap { para =>
      para.split("\\s+").filter(_.nonEmpty).flatMap(split).foldLeft(List.empty[String]) {
        case (Nil, w)                                => List(w)
        case (last :: rest, w) if fits(s"$last $w") => s"$last $w" :: rest
        case (lines, w)                              => w :: lines
      }.reverse match
        case Nil   => List("")
        case lines => lines
    }

  /** Lines cut to `max`, the last ending in "…" when some were dropped. */
  private def clip(g: Graphics2D, lines: List[String], f: Font, width: Int, max: Int): List[String] =
    if lines.size <= max then lines
    else
      val fm = g.getFontMetrics(f)
      val last = Iterator.iterate(lines(max - 1))(s => s.dropRight(1).trim).find(s => fm.stringWidth(s + "…") <= width || s.isEmpty).get
      lines.take(max - 1) :+ (last + "…")

  /** Text in a box at `size` (wrapped and clipped); returns the y below it. */
  private def text(g: Graphics2D, s: String, x: Int, y: Int, width: Int, size: Float, bold: Boolean = false, maxLines: Int = 99, bottom: Int = Height): Int =
    val f = font(size, bold)
    val fm = g.getFontMetrics(f)
    val room = math.max(1, (bottom - y) / fm.getHeight)
    val lines = clip(g, wrap(g, s, f, width), f, width, math.min(maxLines, room))
    g.setFont(f)
    lines.zipWithIndex.foreach((line, i) => str(g, line, x, y + fm.getAscent + i * fm.getHeight))
    y + lines.size * fm.getHeight

  /** The largest size from `max` down to `min` at which the text fits the box whole. */
  private def fit(g: Graphics2D, s: String, width: Int, height: Int, max: Float, min: Float, bold: Boolean): Float =
    Iterator.iterate(max)(_ - 2).takeWhile(_ >= min).find { size =>
      val f = font(size, bold)
      wrap(g, s, f, width).size * g.getFontMetrics(f).getHeight <= height
    }.getOrElse(min)

  /** A string at the pen's font. Liberation Sans has no bold of its own here and Java won't fake
    * one, so bold is the regular glyphs struck again a pixel or two to the right.
    */
  private def str(g: Graphics2D, s: String, x: Int, y: Int): Unit =
    g.drawString(s, x, y)
    if g.getFont.isBold then
      val extra = math.max(1, (g.getFont.getSize2D / 36).round)
      (1 to extra).foreach(dx => g.drawString(s, x + dx, y))

  private def right(g: Graphics2D, s: String, xRight: Int, baseline: Int): Unit =
    str(g, s, xRight - g.getFontMetrics.stringWidth(s), baseline)

  /** The black title bar with white text, and what's on the right of it (the date or a count). */
  private def bar(g: Graphics2D, title: String, side: String): Unit =
    g.fillRect(0, 0, Width, BarHeight)
    g.setColor(Color.WHITE)
    g.setFont(font(30, bold = true))
    str(g, title, Margin, 39)
    g.setFont(font(22))
    right(g, side, Width - Margin, 37)
    g.setColor(Color.BLACK)

  private def label(g: Graphics2D, s: String, x: Int, y: Int, width: Int = Width): Int =
    g.setFont(font(17, bold = true))
    val shown = clipped(g, s.toUpperCase(java.util.Locale.ROOT), width)
    str(g, shown, x, y + 15)
    g.fillRect(x, y + 21, g.getFontMetrics.stringWidth(shown), 2)
    y + 30

  private def done(img: BufferedImage, g: Graphics2D): BufferedImage = { g.dispose(); img }

  // ---- Screens -----------------------------------------------------------------------------

  def glance(c: Content.Glance): BufferedImage =
    val (img, g) = canvas()
    bar(g, c.date, "Family glance")
    val top = BarHeight + 18
    val bottom = Height - 18
    val mid = top + (Height - top) / 2
    c.calendar match
      case None =>
        // Four squares: lunch and bus on top, dance and groceries below.
        val colW = (Width - Margin * 3) / 2
        val (l, r) = (Margin, Margin * 2 + colW)
        g.fillRect(Width / 2 - 1, top, 2, Height - top - 18)
        g.fillRect(l, mid - 10, colW, 2); g.fillRect(r, mid - 10, colW, 2)
        lunchCell(g, c.lunch, l, top, colW, mid - 16)
        busCell(g, c.bus, r, top, colW, mid - 16)
        danceCell(g, c.dance, l, mid, colW, bottom)
        groceriesCell(g, c.groceries, r, mid, colW, bottom)
      case Some(cal) =>
        // The calendar down the left, the other four in two columns beside it.
        val colW = (Width - Margin * 4) / 3
        val (x1, x2, x3) = (Margin, Margin * 2 + colW, Margin * 3 + colW * 2)
        g.fillRect(x2 - Margin / 2 - 1, top, 2, Height - top - 18)
        g.fillRect(x3 - Margin / 2 - 1, top, 2, Height - top - 18)
        g.fillRect(x2, mid - 10, colW, 2); g.fillRect(x3, mid - 10, colW, 2)
        calendarCell(g, cal, x1, top, colW, bottom)
        lunchCell(g, c.lunch, x2, top, colW, mid - 16)
        danceCell(g, c.dance, x2, mid, colW, bottom)
        busCell(g, c.bus, x3, top, colW, mid - 16)
        groceriesCell(g, c.groceries, x3, mid, colW, bottom)
    done(img, g)

  private def calendarCell(g: Graphics2D, cal: Content.Calendar, x: Int, top: Int, w: Int, bottom: Int): Unit =
    val y0 = label(g, "Calendar", x, top)
    if cal.days.isEmpty then text(g, "Nothing on the calendar this week.", x, y0, w, 20, bottom = bottom)
    else
      val timeW = 62
      val f = font(18)
      val lineH = g.getFontMetrics(f).getHeight
      var y = y0
      val rows = cal.days.iterator
      var full = false
      var hidden = 0
      while rows.hasNext && !full do
        val (day, events) = rows.next()
        // A day's heading needs room for itself and at least one event under it.
        if y + 24 + lineH > bottom then { full = true; hidden += events.size }
        else
          g.setFont(font(18, bold = true)); str(g, day, x, y + 17)
          y += 24
          events.foreach { (time, title) =>
            if full || y + lineH > bottom then { full = true; hidden += 1 }
            else
              g.setFont(font(16)); str(g, time, x, y + g.getFontMetrics.getAscent + 1)
              y = text(g, title, x + timeW, y, w - timeW, 18, maxLines = 2, bottom = bottom)
          }
          y += 6
      hidden += rows.map(_._2.size).sum
      if hidden > 0 then
        g.setFont(font(15, bold = true)); right(g, s"+$hidden more", x + w, bottom + 12)

  private def lunchCell(g: Graphics2D, lunch: Option[Content.Lunch], x: Int, top: Int, w: Int, bottom: Int): Unit =
    val y = label(g, lunch.fold("Lunch")(l => s"Lunch · ${l.day}"), x, top)
    lunch match
      case None                  => text(g, "No menu yet.", x, y, w, 22, bottom = bottom)
      case Some(l) if l.noSchool => text(g, l.note.fold("No school")(n => s"No school: $n"), x, y, w, 26, bold = true, bottom = bottom)
      case Some(l)               => text(g, l.items.mkString(", "), x, y, w, if w < 300 then 20 else 24, bottom = bottom)

  private def busCell(g: Graphics2D, buses: List[Content.Bus], x: Int, top: Int, w: Int, bottom: Int): Unit =
    buses match
      case Nil =>
        val y = label(g, "Next bus", x, top)
        text(g, "No buses found.", x, y, w, 22, bottom = bottom)
      case List(bus) =>
        val y = label(g, if w < 300 then "Next bus" else s"Bus to ${bus.to}", x, top)
        bus.trips match
          case Nil => text(g, "No buses found.", x, y, w, 22, bottom = bottom)
          case (time, in) :: rest =>
            g.setFont(font(if w < 300 then 40 else 44, bold = true)); str(g, time, x, y + 42)
            text(g, soon(in, rest.take(2)), x, y + 52, w, 20, bottom = bottom)
      case several =>
        // Each way gets its share: where to, the next time big, then how soon and the one after.
        val y0 = label(g, s"Buses from ${several.head.from}", x, top, w)
        val each = (bottom - y0) / several.size
        several.zipWithIndex.foreach { (bus, i) =>
          val y = y0 + i * each
          g.setFont(font(16, bold = true)); str(g, clipped(g, s"To ${bus.to}", w), x, y + 14)
          bus.trips match
            case Nil => text(g, "None today.", x, y + 20, w, 18, maxLines = 1)
            case (time, in) :: rest =>
              g.setFont(font(30, bold = true)); str(g, time, x, y + 47)
              text(g, soon(in, rest.take(1)), x, y + 53, w, 17, maxLines = 1)
        }

  private def soon(in: Int, rest: List[(String, Int)]): String =
    (s"in ${minutes(in)}" :: Option.when(rest.nonEmpty)("then " + rest.map(_._1).mkString(", ")).toList).mkString(" · ")

  /** One line cut to fit `width` with "…", at the pen's font. */
  private def clipped(g: Graphics2D, s: String, width: Int): String =
    val fm = g.getFontMetrics
    if fm.stringWidth(s) <= width then s
    else Iterator.iterate(s)(_.dropRight(1).trim).find(t => fm.stringWidth(t + "…") <= width || t.isEmpty).get + "…"

  private def danceCell(g: Graphics2D, dance: Content.Dance, x: Int, top: Int, w: Int, bottom: Int): Unit =
    val y = label(g, "Move the Butte", x, top)
    val y2 = dance.show.fold(y) { (title, days) =>
      g.setFont(font(44, bold = true)); str(g, days.toString, x, y + 42)
      val dw = g.getFontMetrics.stringWidth(days.toString)
      val below = text(g, s"${Phrase.plural(days.toInt, "day")} to $title", x + dw + 10, y + 14, w - dw - 10, 20, maxLines = 2)
      math.max(y + 54, below + 6)
    }
    dance.next.foreach((title, when, place) => text(g, s"Next: $title, $when · $place", x, y2, w, if w < 300 then 18 else 19, bottom = bottom))
    if dance.next.isEmpty && dance.show.isEmpty then text(g, "The season's done.", x, y, w, 22)

  private def groceriesCell(g: Graphics2D, groceries: Option[Content.Groceries], x: Int, top: Int, w: Int, bottom: Int): Unit =
    val y = label(g, groceries.fold("Groceries")(gr => s"Groceries · ${gr.count}"), x, top)
    groceries match
      case None                     => text(g, "List isn't reachable.", x, y, w, 22)
      case Some(gr) if gr.count == 0 => text(g, "Nothing to buy.", x, y, w, 22)
      case Some(gr)                 => text(g, gr.sections.flatMap(_._2).mkString(", "), x, y, w, if w < 300 then 19 else 21, bottom = bottom)

  def groceries(c: Option[Content.Groceries], date: String): BufferedImage =
    val (img, g) = canvas()
    bar(g, "Groceries", c.fold(date)(x => s"${x.count} to buy"))
    c match
      case None                    => text(g, "The List app isn't reachable right now.", Margin, BarHeight + 30, Width - 2 * Margin, 30)
      case Some(x) if x.count == 0 => text(g, "Nothing on the list. Nice.", Margin, BarHeight + 30, Width - 2 * Margin, 36, bold = true)
      case Some(x) =>
        // Sections flow down three columns; an item that doesn't fit ends the list with "+N more".
        val cols = 3
        val colW = (Width - Margin * (cols + 1)) / cols
        val f = font(21); val fh = g.getFontMetrics(f).getHeight
        val bottom = Height - 14
        var col = 0
        var y = BarHeight + 14
        var shown = 0
        def nextCol(): Boolean = { col += 1; y = BarHeight + 14; col < cols }
        val rows = x.sections.flatMap((s, items) => (true, s) :: items.map(i => (false, i)))
        val it = rows.iterator
        var stop = false
        while it.hasNext && !stop do
          val (isSection, s) = it.next()
          val h = if isSection then 30 else fh
          if y + h > bottom && !nextCol() then stop = true
          else
            val cx = Margin + col * (colW + Margin)
            if isSection then label(g, s, cx, y + 4)
            else
              g.drawRect(cx, y + 6, 14, 14)
              text(g, s, cx + 24, y, colW - 24, 21, maxLines = 1)
              shown += 1
            y += h
        if stop then
          g.setFont(font(18, bold = true)); right(g, s"+${x.count - shown} more", Width - Margin, Height - 10)
    done(img, g)

  def bus(buses: List[Content.Bus], date: String): BufferedImage =
    val (img, g) = canvas()
    bar(g, "Next bus", date)
    buses match
      case Nil => text(g, "Pick your stop on the TRMNL page.", Margin, BarHeight + 30, Width - 2 * Margin, 30)
      case List(b) =>
        val y = text(g, s"${b.from}  →  ${b.to}", Margin, BarHeight + 20, Width - 2 * Margin, 30, bold = true, maxLines = 2)
        b.trips match
          case Nil => text(g, "No direct buses between those stops.", Margin, y + 20, Width - 2 * Margin, 28)
          case (time, in) :: rest =>
            g.setFont(font(120, bold = true)); str(g, time, Margin, y + 130)
            g.setFont(font(34)); str(g, s"in ${minutes(in)}", Margin + 6, y + 182)
            val x = Width / 2 + 120
            label(g, "Then", x, y + 20)
            rest.take(5).zipWithIndex.foreach { case ((t, m), i) =>
              g.setFont(font(30, bold = true)); str(g, t, x, y + 82 + i * 46)
              g.setFont(font(20)); str(g, minutes(m), x + 150, y + 82 + i * 46)
            }
      case several =>
        // Side by side, one column each way, from the same stop.
        val cols = several.take(2)
        val colW = (Width - Margin * 3) / 2
        val top = BarHeight + 18
        g.fillRect(Width / 2 - 1, top + 34, 2, Height - top - 52)
        g.setFont(font(20)); str(g, clipped(g, s"From ${cols.head.from}", Width - 2 * Margin), Margin, top + 18)
        cols.zipWithIndex.foreach { (b, i) =>
          val x = Margin + i * (colW + Margin)
          val y = top + 40
          g.setFont(font(28, bold = true)); str(g, clipped(g, s"To ${b.to}", colW), x, y + 26)
          b.trips match
            case Nil => text(g, "No buses today.", x, y + 44, colW, 26)
            case (time, in) :: rest =>
              val size = Iterator.iterate(84f)(_ - 4).find(sz => g.getFontMetrics(font(sz, bold = true)).stringWidth(time) <= colW - 4 || sz <= 40).get
              g.setFont(font(size, bold = true)); str(g, time, x, y + 44 + size.toInt)
              g.setFont(font(26)); str(g, s"in ${minutes(in)}", x + 2, y + 84 + size.toInt)
              rest.take(3).zipWithIndex.foreach { case ((t, m), j) =>
                val ly = y + 134 + size.toInt + j * 34
                g.setFont(font(24, bold = true)); str(g, t, x + 2, ly)
                g.setFont(font(18)); str(g, minutes(m), x + 136, ly)
              }
        }
    done(img, g)

  def fun(c: Content.Fun, date: String): BufferedImage =
    val (img, g) = canvas()
    c match
      case Content.Fun.Saying(s, by, when) =>
        bar(g, "Overheard", when)
        val box = Width - 4 * Margin
        val quoted = s"“$s”"
        val size = fit(g, quoted, box, 300, 64, 22, bold = true)
        text(g, quoted, 2 * Margin, BarHeight + 40, box, size, bold = true, bottom = Height - 70)
        g.setFont(font(22)); right(g, s"— written down by $by", Width - 2 * Margin, Height - 30)
      case Content.Fun.Recipe(title, ingredients) =>
        bar(g, "From the cookbook", date)
        val y = text(g, title, Margin, BarHeight + 16, Width - 2 * Margin, 40, bold = true, maxLines = 2)
        val colW = (Width - Margin * 3) / 2
        val (a, b) = ingredients.splitAt((ingredients.size + 1) / 2)
        List(a -> Margin, b -> (Margin * 2 + colW)).foreach { (items, x) =>
          items.foldLeft(y + 12)((yy, i) => text(g, "• " + i, x, yy, colW, 24, maxLines = 2, bottom = Height - 10))
        }
      case Content.Fun.Nothing =>
        bar(g, "Fun", date)
        text(g, "Write down a saying or add a recipe, and it shows up here.", Margin, BarHeight + 40, Width - 2 * Margin, 32)
    done(img, g)

  /** The quick message: a photo (already dithered, 800x480) with any text in a band along the
    * bottom, or the text alone, as large as it fits.
    */
  def message(text0: String, photo: Option[Array[Byte]], date: String): BufferedImage =
    val (img, g) = canvas()
    photo.flatMap(p => Try(ImageIO.read(ByteArrayInputStream(p))).toOption.flatMap(Option(_))) match
      case Some(p) =>
        g.drawImage(p, 0, 0, null)
        if text0.trim.nonEmpty then
          val size = fit(g, text0, Width - 2 * Margin, 84, 40, 18, bold = true)
          val lines = wrap(g, text0, font(size, bold = true), Width - 2 * Margin).size
          val h = math.min(110, lines * g.getFontMetrics(font(size, bold = true)).getHeight + 20)
          g.setColor(Color.WHITE); g.fillRect(0, Height - h, Width, h)
          g.setColor(Color.BLACK); g.fillRect(0, Height - h, Width, 2)
          text(g, text0, Margin, Height - h + 10, Width - 2 * Margin, size, bold = true)
      case None if text0.trim.nonEmpty =>
        val size = fit(g, text0, Width - 4 * Margin, Height - 4 * Margin, 96, 20, bold = true)
        val f = font(size, bold = true)
        val lines = wrap(g, text0, f, Width - 4 * Margin)
        val fm = g.getFontMetrics(f)
        val top = (Height - lines.size * fm.getHeight) / 2
        g.setFont(f)
        lines.zipWithIndex.foreach((l, i) => str(g, l, (Width - fm.stringWidth(l)) / 2, top + fm.getAscent + i * fm.getHeight))
      case None =>
        bar(g, "Message", date)
        text(g, "No message yet. Write one on the TRMNL page.", Margin, BarHeight + 40, Width - 2 * Margin, 30)
    done(img, g)

  /** What an unclaimed display shows: where to go and the code to type. */
  def claim(code: String, site: String): BufferedImage =
    val (img, g) = canvas()
    bar(g, "Hello!", "TRMNL")
    text(g, "To set up this display, open", Margin, BarHeight + 40, Width - 2 * Margin, 30)
    text(g, site, Margin, BarHeight + 84, Width - 2 * Margin, 36, bold = true)
    text(g, "and claim it with this code:", Margin, BarHeight + 150, Width - 2 * Margin, 30)
    g.setFont(font(110, bold = true)); str(g, code, Margin, BarHeight + 320)
    done(img, g)

  /** A photo for the display: scaled to cover 800x480 (centered crop), grayscale, and dithered
    * (Floyd–Steinberg) to black and white. Left for the caller: whether it's an image at all.
    */
  def dither(source: BufferedImage): BufferedImage =
    val scale = math.max(Width.toDouble / source.getWidth, Height.toDouble / source.getHeight)
    val (w, h) = ((source.getWidth * scale).round.toInt, (source.getHeight * scale).round.toInt)
    val gray = BufferedImage(Width, Height, BufferedImage.TYPE_BYTE_GRAY)
    val g = gray.createGraphics()
    g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BICUBIC)
    g.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY)
    g.setColor(Color.WHITE); g.fillRect(0, 0, Width, Height)
    g.drawImage(source, (Width - w) / 2, (Height - h) / 2, w, h, null)
    g.dispose()
    val px = Array.tabulate(Height, Width)((y, x) => (gray.getRaster.getSample(x, y, 0)).toDouble)
    val out = BufferedImage(Width, Height, BufferedImage.TYPE_BYTE_BINARY)
    val raster = out.getRaster
    for y <- 0 until Height; x <- 0 until Width do
      val old = px(y)(x)
      val v = if old < 128 then 0.0 else 255.0
      raster.setSample(x, y, 0, if v > 0 then 1 else 0)
      val err = old - v
      if x + 1 < Width then px(y)(x + 1) += err * 7 / 16
      if y + 1 < Height then
        if x > 0 then px(y + 1)(x - 1) += err * 3 / 16
        px(y + 1)(x) += err * 5 / 16
        if x + 1 < Width then px(y + 1)(x + 1) += err * 1 / 16
    out

  private def minutes(m: Int): String =
    if m < 60 then s"$m min" else if m % 60 == 0 then s"${m / 60} hr" else s"${m / 60} hr ${m % 60} min"
