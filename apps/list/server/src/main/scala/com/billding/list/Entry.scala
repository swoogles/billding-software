package com.billding.list

import com.billding.cookbook.{Ingredients, Text}

/** One typed piece read the way a recipe's ingredient line is read (platform/cookbook): "2 cups flour" is 2, cup, flour.
  * `key` is the name normalized (lowercase, no accents, singular), so "Eggs" and "egg" are one item.
  */
final case class Entry(name: String, key: String, amount: Option[Double], unit: Option[String])

object Entry:
  /** Units the cookbook parser doesn't know but a shopping list often has ("2 gallons milk"). */
  private val ShoppingUnits = Set(
    "gallon", "gallons", "gal", "quart", "quarts", "qt", "pint", "pints", "pt", "jar", "jars", "bag", "bags",
    "box", "boxes", "bottle", "bottles", "carton", "cartons", "pack", "packs", "loaf", "loaves", "dozen", "bar", "bars",
    "tub", "tubs", "block", "blocks", "roll", "rolls", "container", "containers",
  )

  def parse(text: String): Entry =
    val clean = text.trim.replaceAll("\\s+", " ")
    val i     = Ingredients.parseLine(clean, "")
    val words = i.name.split(" ").toList.filter(_.nonEmpty)
    val (unit, name) =
      if i.unit.isEmpty && i.amount.isDefined && words.size > 1 && ShoppingUnits.contains(words.head.toLowerCase) then
        (Some(words.head.toLowerCase), words.tail.mkString(" "))
      else (i.unit, i.name)
    // A line that was all amount ("2") or prep keeps what was typed as its name.
    val shown = if name.trim.isEmpty then clean else name.trim
    Entry(shown, key(shown), if name.trim.isEmpty then None else i.amount, if name.trim.isEmpty then None else unit)

  /** "Ripe Tomatoes " is "ripe tomato": lowercase, accents dropped, spaces tidied, last word singular. */
  def key(name: String): String =
    val words = Text.fold(name).replaceAll("[^\\p{L}\\p{N}&' ]", " ").trim.split("\\s+").toList.filter(_.nonEmpty)
    words match
      case Nil => ""
      case ws  => (ws.init :+ singular(ws.last)).mkString(" ")

  private def singular(w: String): String =
    if w.length <= 3 then w
    else if w.endsWith("ies") then w.dropRight(3) + "y"
    else if w.endsWith("oes") || w.endsWith("ches") || w.endsWith("shes") || w.endsWith("xes") then w.dropRight(2)
    else if w.endsWith("ss") || w.endsWith("us") then w
    else if w.endsWith("s") then w.dropRight(1)
    else w

/** The section a new item goes under: whatever someone picked for that name before, else a guess
  * from the words in it, else Other.
  */
object SectionGuess:
  val Other = "Other"

  private val Keywords: List[(String, List[String])] = List(
    "Produce" -> List(
      "apple", "banana", "orange", "lemon", "lime", "grape", "berry", "strawberry", "blueberry", "raspberry", "avocado",
      "tomato", "potato", "onion", "garlic", "shallot", "carrot", "celery", "lettuce", "spinach", "kale", "arugula",
      "cucumber", "zucchini", "squash", "pepper", "jalapeno", "broccoli", "cauliflower", "cabbage", "mushroom",
      "cilantro", "parsley", "basil", "mint", "dill", "thyme", "rosemary", "ginger", "scallion", "leek", "corn",
      "pear", "peach", "plum", "melon", "watermelon", "cantaloupe", "mango", "pineapple", "kiwi", "cherry", "fruit",
      "salad", "greens", "herb", "beet", "radish", "asparagus", "green bean", "pea", "sweet potato", "yam", "chive",
    ),
    "Bakery" -> List("bread", "bagel", "bun", "roll", "tortilla", "pita", "croissant", "muffin", "baguette", "naan", "cake", "loaf", "english muffin"),
    "Meat & Seafood" -> List(
      "chicken", "beef", "pork", "turkey", "bacon", "sausage", "ham", "steak", "ground", "lamb", "salmon", "tuna steak",
      "shrimp", "fish", "cod", "tilapia", "halibut", "crab", "scallop", "meat", "chorizo", "prosciutto", "salami", "brisket",
    ),
    "Dairy & Eggs" -> List(
      "milk", "egg", "cheese", "butter", "yogurt", "yoghurt", "cream", "sour cream", "half and half", "cheddar",
      "mozzarella", "parmesan", "feta", "ricotta", "cottage cheese", "cream cheese", "kefir", "oat milk", "almond milk",
    ),
    "Frozen" -> List("frozen", "ice cream", "popsicle", "pizza", "waffle", "ice"),
    "Pantry" -> List(
      "flour", "sugar", "salt", "rice", "pasta", "spaghetti", "noodle", "bean", "lentil", "oil", "olive oil", "vinegar",
      "sauce", "soup", "broth", "stock", "cereal", "oat", "oatmeal", "honey", "syrup", "peanut butter", "jam", "jelly",
      "spice", "cinnamon", "cumin", "paprika", "oregano", "vanilla", "baking", "yeast", "can", "canned", "tomato paste",
      "black pepper", "peppercorn", "ketchup", "mustard", "mayo", "mayonnaise", "salsa", "quinoa", "breadcrumb", "cornstarch", "coconut milk", "tuna",
    ),
    "Snacks" -> List("chip", "cracker", "cookie", "pretzel", "popcorn", "nut", "almond", "cashew", "granola", "candy", "chocolate", "snack", "bar"),
    "Beverages" -> List("water", "juice", "soda", "coffee", "tea", "beer", "wine", "seltzer", "sparkling", "kombucha", "lemonade", "drink"),
    "Household" -> List(
      "paper towel", "toilet paper", "napkin", "trash bag", "garbage bag", "foil", "plastic wrap", "detergent", "soap",
      "dish", "sponge", "cleaner", "bleach", "battery", "light bulb", "ziploc", "laundry", "dishwasher",
    ),
    "Personal care" -> List(
      "shampoo", "conditioner", "toothpaste", "toothbrush", "floss", "deodorant", "lotion", "sunscreen", "razor",
      "tissue", "vitamin", "medicine", "bandage", "diaper", "wipe", "body wash", "tampon", "pad",
    ),
  )

  /** Words that make a tomato a can or jar off the shelf rather than a fresh one ("crushed tomatoes"). */
  private val TomatoProducts = List(
    "canned", "can", "jarred", "jar", "crushed", "diced", "paste", "sauce", "puree", "pureed", "stewed", "whole peeled",
    "peeled", "sun dried", "sundried", "fire roasted", "san marzano", "passata", "strained",
  )

  private val Phrases: List[(String, String)] =
    Keywords.flatMap((section, words) => words.map(w => Entry.key(w) -> section))

  /** A guess from the name's key alone ("ripe tomato" is Produce); Other when nothing matches.
    * The word that names the thing usually comes last, so the match ending latest wins ("tortilla
    * chip" is Snacks), then the longest ("peanut butter" beats "butter"). Anything frozen is Frozen.
    */
  def guess(key: String): String =
    val padded = s" $key "
    if padded.contains(" frozen ") then "Frozen"
    else if padded.contains(" tomato") && TomatoProducts.exists(w => padded.contains(s" $w ")) then "Pantry"
    else
      val found = Phrases.flatMap { (phrase, section) =>
        val at = padded.lastIndexOf(s" $phrase ")
        Option.when(at >= 0)((at + phrase.length, phrase.length, section))
      }
      found.maxByOption((end, length, _) => (end, length)).map(_._3).getOrElse(Other)

  def isSection(s: String): Boolean = Api.Sections.contains(s)
