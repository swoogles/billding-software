package com.billding.list

import com.billding.cookbook.{Amounts, Units}
import squants.mass.{Grams, Kilograms, MassUnit, Ounces, Pounds}
import squants.space.{FluidOunces, Litres, Millilitres, Tablespoons, Teaspoons, UsCups, UsGallons, UsPints, UsQuarts, VolumeUnit}

/** How much of one thing a list needs, added up from its parts ("1 cup" from one recipe, "2 tbsp"
  * from another). A list item keeps its parts, never only their sum, so taking one away is just
  * adding up the rest again ([[without]]).
  *
  * Each part is one of:
  *   - '''volume''': tsp, tbsp, cup, fl oz, pt, qt, gal, ml, l (US customary, via squants);
  *   - '''mass''': oz, lb, g, kg ("oz" is always weight; "fl oz" is volume);
  *   - '''count''': an amount with no unit ("2" eggs);
  *   - '''opaque''': any other unit (clove, can, bunch, pinch, package, jar, …), which only adds to
  *     the same unit;
  *   - '''nothing''': no amount at all ("salt"), which adds nothing to the text.
  *
  * Units are read the way Feasts reads them ([[Units.matchUnit]]), plus pints, quarts and gallons.
  *
  * '''How the total reads.''' Parts add up within their kind; volume never turns into mass. Kinds
  * that can't add show side by side, in the order they first appear: "2 cups + 200 g + 1 can".
  * Within volume or mass:
  *
  *   1. If every part used the same unit, the total keeps it: 2 tbsp + 3 tbsp is "5 tbsp".
  *   2. Otherwise the total is shown in the system (US or metric) of the largest part, in the
  *      largest unit of that system's ladder (tsp, tbsp, cup, qt, gal; oz, lb; ml, l; g, kg) whose
  *      number is at least that unit's minimum (1, but ¼ for a cup and 0 for the smallest unit),
  *      at most its maximum (6 tsp, 8 tbsp, 16 oz, 1000 ml or g; past those a bigger unit reads
  *      better) and clean: a whole number or a cooking fraction in US units (halves, thirds and quarters
  *      of a cup; halves of a tablespoon; halves and quarters of quarts, gallons, pounds and
  *      ounces; down to eighths of a teaspoon), a number with one decimal place in litres and kilograms, and any
  *      number (rounded to a whole one) in millilitres and grams. So 3 tsp is "1 tbsp", 16 tbsp
  *      "1 cup", 24 oz "1½ lbs" and 1500 g "1.5 kg".
  *   3. If no unit is clean (an awkward sum, often across systems), it falls back to at most two
  *      units, largest first: the biggest clean amount of the larger unit that fits, then the
  *      rest in the largest smaller unit where it reads cleanly, rounded to the nearest cooking
  *      fraction if it never does. 1⅓ cups + 1 tbsp stays "1⅓ cups + 1 tbsp", 1 cup + 2 tbsp
  *      "1 cup + 2 tbsp" (not 18 tbsp), 18 oz "1 lb + 2 oz" and 7 tsp "2 tbsp + 1 tsp".
  */
object Quantities:

  /** One part: an amount and unit as a recipe or a person wrote them. */
  final case class Part(amount: Option[Double], unit: Option[String])

  object Part:
    /** A part read from text like "1 1/2 cups" or "2" (platform/cookbook's amount and unit parsing). */
    def parse(text: String): Part =
      val words  = text.trim.split("\\s+").toList.filter(_.nonEmpty)
      val (a, u) = words.span(w => Amounts.parse(w).isDefined)
      Part(Amounts.parse(a.mkString(" ")), Option.when(u.nonEmpty)(u.mkString(" ")))

  /** What kind of quantity a part is. */
  enum Kind:
    case Volume(millilitres: Double, unit: String)
    case Mass(grams: Double, unit: String)
    case Count(amount: Double)
    case Opaque(amount: Double, unit: String)
    case NoAmount

  private enum System:
    case Us, Metric

  /** A unit we can convert: its name as shown, system, and how readable numbers in it are. */
  private final case class Measure(name: String, system: System, minimum: Double, cleanDenominators: List[Int], maximum: Double = Double.MaxValue):
    /** Readable in this unit: clean, and (once snapped, so 0.995 tbsp counts as 1) in range. */
    def fits(n: Double): Boolean = clean(n) && snap(n) >= minimum && snap(n) <= maximum

    def clean(n: Double): Boolean =
      if cleanDenominators.isEmpty then true
      else cleanDenominators.exists(d => math.abs(n * d - math.round(n * d)) < 0.01 * d)

    def snap(n: Double): Double =
      if cleanDenominators.isEmpty then math.round(n).toDouble
      else cleanDenominators.map(d => math.round(n * d).toDouble / d).minBy(v => math.abs(v - n))

    def floorClean(n: Double): Double =
      if cleanDenominators.isEmpty then math.floor(n)
      else cleanDenominators.map(d => math.floor(n * d + 0.01 * d) / d).max

  private val UsFractions     = List(1, 2, 3, 4)
  private val Tenths          = List(10)
  private val AnyWholeNumber  = Nil

  private val volumes: Map[String, (VolumeUnit, Measure)] = Map(
    "tsp"   -> (Teaspoons, Measure("tsp", System.Us, 0, List(1, 2, 3, 4, 8), maximum = 6)),
    "tbsp"  -> (Tablespoons, Measure("tbsp", System.Us, 1, List(1, 2), maximum = 8)),
    "fl oz" -> (FluidOunces, Measure("fl oz", System.Us, 1, UsFractions)),
    "cup"   -> (UsCups, Measure("cup", System.Us, 0.25, UsFractions)),
    "pt"    -> (UsPints, Measure("pt", System.Us, 1, UsFractions)),
    "qt"    -> (UsQuarts, Measure("qt", System.Us, 1, List(1, 2, 4))),
    "gal"   -> (UsGallons, Measure("gal", System.Us, 1, List(1, 2, 4))),
    "ml"    -> (Millilitres, Measure("ml", System.Metric, 0, AnyWholeNumber, maximum = 1000)),
    "l"     -> (Litres, Measure("l", System.Metric, 1, Tenths)),
  )
  private val masses: Map[String, (MassUnit, Measure)] = Map(
    "oz" -> (Ounces, Measure("oz", System.Us, 0, List(1, 2, 4), maximum = 16)),
    "lb" -> (Pounds, Measure("lb", System.Us, 1, List(1, 2, 4))),
    "g"  -> (Grams, Measure("g", System.Metric, 0, AnyWholeNumber, maximum = 1000)),
    "kg" -> (Kilograms, Measure("kg", System.Metric, 1, Tenths)),
  )

  /** Largest first: the units a mixed total may be shown in. */
  private val volumeLadder = Map(System.Us -> List("gal", "qt", "cup", "tbsp", "tsp"), System.Metric -> List("l", "ml"))
  private val massLadder   = Map(System.Us -> List("lb", "oz"), System.Metric -> List("kg", "g"))

  private val extraAliases = Map(
    "pint" -> "pt", "pints" -> "pt", "pts" -> "pt",
    "quart" -> "qt", "quarts" -> "qt", "qts" -> "qt",
    "gallon" -> "gal", "gallons" -> "gal", "gals" -> "gal",
    "fl. oz" -> "fl oz", "fl oz." -> "fl oz", "fl. oz." -> "fl oz", "fluid oz" -> "fl oz",
  )

  /** A unit as Feasts knows it ("cups" is "cup", "ounces" is "oz", "fluid ounces" is "fl oz"), or
    * an unknown one lowercased and singular ("Jars" is "jar"), so the same unit adds up.
    */
  def normalizeUnit(unit: String): String =
    val text = unit.trim.toLowerCase.replaceAll("\\s+", " ")
    Units.matchUnit(text).orElse(extraAliases.get(text)).getOrElse {
      if text.length > 3 && text.endsWith("s") && !text.endsWith("ss") then text.dropRight(1) else text
    }

  def kind(part: Part): Kind = part.amount.filter(_ > 0) match
    case None => Kind.NoAmount
    case Some(n) =>
      part.unit.map(_.trim).filter(_.nonEmpty).map(normalizeUnit) match
        case None => Kind.Count(n)
        case Some(u) =>
          volumes.get(u).map((v, _) => Kind.Volume(v(n).toMillilitres, u))
            .orElse(masses.get(u).map((m, _) => Kind.Mass(m(n).toGrams, u)))
            .getOrElse(Kind.Opaque(n, u))

  /** The total of these parts as text: "1 tbsp", "2 cups + 200 g", "5", or "" when no part has an
    * amount.
    */
  def total(parts: Seq[Part]): String =
    val kinds = parts.map(kind).filter(_ != Kind.NoAmount)
    // One group per thing that adds up, in the order each first appears.
    val groups = kinds.groupBy(groupKey).toList.sortBy((key, _) => kinds.indexWhere(k => groupKey(k) == key))
    groups.flatMap((_, ks) => show(ks)).mkString(" + ")

  /** The total with the part at `index` taken away. */
  def without(parts: Seq[Part], index: Int): String = total(parts.patch(index, Nil, 1))

  private def groupKey(k: Kind): String = k match
    case Kind.Volume(_, _)  => "volume"
    case Kind.Mass(_, _)    => "mass"
    case Kind.Count(_)      => "count"
    case Kind.Opaque(_, u)  => s"opaque:$u"
    case Kind.NoAmount       => "none"

  private def show(ks: Seq[Kind]): List[String] = ks.head match
    case Kind.Count(_) => List(Amounts.format(Some(ks.collect { case Kind.Count(n) => n }.sum)))
    case Kind.Opaque(_, u) =>
      val n = ks.collect { case Kind.Opaque(n, _) => n }.sum
      List(text(n, u))
    case Kind.Volume(_, _) =>
      val parts = ks.collect { case Kind.Volume(ml, u) => (ml, u) }
      showMeasured(parts, u => volumes(u)._2, (ml, u) => Millilitres(ml).to(volumes(u)._1), volumeLadder)
    case Kind.Mass(_, _) =>
      val parts = ks.collect { case Kind.Mass(g, u) => (g, u) }
      showMeasured(parts, u => masses(u)._2, (g, u) => Grams(g).to(masses(u)._1), massLadder)
    case Kind.NoAmount => Nil

  /** Volume or mass: `parts` are (amount in the base unit, unit written); `in` converts a base
    * amount into a unit.
    */
  private def showMeasured(
      parts: Seq[(Double, String)],
      measure: String => Measure,
      in: (Double, String) => Double,
      ladder: Map[System, List[String]],
  ): List[String] =
    val base  = parts.map(_._1).sum
    val units = parts.map(_._2).distinct
    if units.size == 1 then List(text(in(base, units.head), units.head))
    else
      val system = measure(parts.maxBy(_._1)._2).system
      val rungs  = ladder(system)
      rungs.find(u => measure(u).fits(in(base, u))) match
        case Some(u) => List(text(measure(u).snap(in(base, u)), u))
        case None    => mixed(base, rungs, measure, in)

  /** No single clean unit: the largest unit's biggest clean amount, then the rest in one smaller
    * unit.
    */
  private def mixed(
      base: Double,
      rungs: List[String],
      measure: String => Measure,
      in: (Double, String) => Double,
  ): List[String] =
    val firstUnit = rungs.find(u => in(base, u) >= math.max(measure(u).minimum, 1e-9) && measure(u).floorClean(in(base, u)) > 0).getOrElse(rungs.last)
    val first     = measure(firstUnit).floorClean(in(base, firstUnit))
    val restBase  = base - base * first / in(base, firstUnit)
    val smaller   = rungs.dropWhile(_ != firstUnit).drop(1)
    val rest =
      if smaller.isEmpty || in(restBase, smaller.last) < 0.01 then None
      else
        smaller.find(u => measure(u).fits(in(restBase, u)))
          .orElse(smaller.find(u => in(restBase, u) >= measure(u).minimum))
          .map(u => u -> measure(u).snap(in(restBase, u)))
          .filter(_._2 > 0)
    if first <= 0 then rest.toList.map(textOf) else text(first, firstUnit) :: rest.toList.map(textOf)

  private def textOf(pair: (String, Double)): String = text(pair._2, pair._1)

  private def text(n: Double, unit: String): String =
    val metric = volumes.get(unit).orElse(masses.get(unit)).exists(_._2.system == System.Metric)
    val amount =
      if metric then
        val r = math.round(n * 10) / 10.0
        if r == math.floor(r) then r.toLong.toString else r.toString
      else Amounts.format(Some(n))
    val name =
      if Units.isUnit(unit) || volumes.contains(unit) then Units.format(unit, Some(n))
      else if n > 1 && List("s", "x", "ch", "sh").exists(unit.endsWith) then unit + "es"
      else if n > 1 then unit + "s"
      else unit
    s"$amount $name"
