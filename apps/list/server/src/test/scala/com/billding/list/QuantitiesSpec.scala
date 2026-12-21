package com.billding.list

import com.billding.list.Quantities.{Kind, Part}
import zio.test.*

object QuantitiesSpec extends ZIOSpecDefault:
  private def p(text: String): Part = Part.parse(text)

  /** Parts as a recipe writes them, and how their total should read. */
  private val totals: List[(String, List[Part], String)] = List(
    ("tsp and tbsp make tablespoons", List(p("3 tsp"), p("1 tbsp")), "2 tbsp"),
    ("a teaspoon and a tablespoon stay teaspoons", List(p("1 tsp"), p("1 tbsp")), "4 tsp"),
    ("16 tablespoons are a cup", List(p("15 tbsp"), p("3 tsp")), "1 cup"),
    ("the same unit keeps it", List(p("8 tbsp"), p("8 tbsp")), "16 tbsp"),
    ("too many teaspoons become tablespoons and teaspoons", List(p("4 tsp"), p("1 tbsp")), "2 tbsp + 1 tsp"),
    ("cups and ml: metric when the ml part is bigger", List(p("1 cup"), p("250 ml")), "487 ml"),
    ("cups and ml: cups when the cup part is bigger", List(p("2 cups"), p("100 ml")), "2⅓ cups + 1½ tbsp"),
    ("litres and ml", List(p("1 l"), p("500 ml")), "1.5 l"),
    ("oz and lb make pounds", List(p("8 oz"), p("1 lb")), "1½ lbs"),
    ("awkward ounces split into pounds and ounces", List(p("2 oz"), p("1 lb")), "1 lb + 2 oz"),
    ("grams make kilograms", List(p("1000 g"), p("0.5 kg")), "1.5 kg"),
    ("a cup and grams stay side by side", List(p("1 cup"), p("200 g")), "1 cup + 200 g"),
    ("cans add up", List(p("1 can"), p("2 cans")), "3 cans"),
    ("a can and a cup stay side by side", List(p("1 can"), p("1 cup")), "1 can + 1 cup"),
    ("unknown units add to the same unit only", List(p("1 jar"), p("2 Jars"), p("1 box")), "3 jars + 1 box"),
    ("1⅓ cups + 1 tbsp stays that way", List(p("1⅓ cups"), p("1 tbsp")), "1⅓ cups + 1 tbsp"),
    ("a cup and two tablespoons read as such", List(p("1 cup"), p("2 tbsp")), "1 cup + 2 tbsp"),
    ("counts add: 2 + 3 eggs", List(p("2"), p("3")), "5"),
    ("no amount adds nothing", List(Part(None, None)), ""),
    ("no amount next to an amount", List(Part(None, Some("cup")), p("2 cups")), "2 cups"),
    ("fl oz is volume", List(p("8 fl oz"), p("1 cup")), "2 cups"),
    ("oz is weight, so it doesn't add to fl oz", List(p("8 fl oz"), p("8 oz")), "8 fl oz + 8 oz"),
    ("fluid ounces written out", List(Part(Some(4), Some("fluid ounces")), p("4 fl oz")), "8 fl oz"),
    ("pints and quarts", List(Part(Some(1), Some("pint")), Part(Some(1), Some("quart"))), "1½ qt"),
  )

  def spec = suite("Quantities")(
    suite("totals")(totals.map((name, parts, expected) =>
      test(name)(assertTrue(Quantities.total(parts) == expected))
    )*),
    test("taking one part away is adding up the rest") {
      val parts = List(p("1 cup"), p("2 tbsp"), p("200 g"))
      assertTrue(
        Quantities.total(parts) == "1 cup + 2 tbsp + 200 g",
        Quantities.without(parts, 2) == "1 cup + 2 tbsp",
        Quantities.without(parts, 1) == "1 cup + 200 g",
        Quantities.without(List(p("1 can")), 0) == "",
      )
    },
    test("parts are read the way Feasts reads units") {
      assertTrue(
        p("1 1/2 cups") == Part(Some(1.5), Some("cups")),
        Quantities.kind(p("2 ounces")) match { case Kind.Mass(_, "oz") => true; case _ => false },
        Quantities.kind(p("2 fl oz")) match { case Kind.Volume(_, "fl oz") => true; case _ => false },
        Quantities.kind(p("3 cloves")) == Kind.Opaque(3, "clove"),
        Quantities.kind(p("3")) == Kind.Count(3),
        Quantities.kind(Part(None, Some("can"))) == Kind.NoAmount,
      )
    },
  )
