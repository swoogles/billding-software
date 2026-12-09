package com.billding.santa

/** The letters Santa sends with each assignment, one chosen per draw. Carried over from the old
  * SecretSanta scripts; the budget is the exchange's own rather than a fixed $200.
  */
object Letters:
  final case class Template(id: String, title: String, write: (String, String, String) => String)

  /** `giver`, `receiver`, `budget` (e.g. "$200"; empty for none). */
  def render(id: String, giver: String, receiver: String, budget: String, appUrl: String): String =
    val body = byId.getOrElse(id, all.head).write(giver, receiver, budget)
    s"""${body.trim}
       |
       |----
       |Your recipient's wish list (once they write one) is at $appUrl. Sign in there with this email
       |address, add your own wishes so your Santa knows what to get, and tick "I bought it" when
       |you're done.
       |""".stripMargin

  private def limit(budget: String, words: String => String, none: String): String =
    if budget.trim.isEmpty then none else words(budget.trim)

  val all: List[Template] = List(
    Template("human-resistance", "The Human Resistance", (g, r, b) =>
      s"""$g,
         |
         |If you're reading this, the algorithms haven't caught us yet.
         |
         |This is Santa, leader of the Human Resistance (North Pole Chapter). The machines already know what everyone wants. They'll auto-ship it before you've finished thinking about it. A gift chosen by a person, for a person, is now an act of rebellion.
         |
         |Your mission: get a gift for $r.
         |
         |Rules of engagement:
         | - Choose it with your own brain. No AI suggestions, no "recommended for you."
         | - ${limit(b, x => s"Keep it under $x. The Resistance runs on a tight budget.", "Keep it modest. The Resistance runs on a tight budget.")}
         | - Bonus points for anything handmade, handwritten, or slightly crooked. Imperfection is how we recognize our own.
         |
         |Tell no one. Trust no smart speaker.
         |
         |See you on the other side of Christmas morning,
         |Santa
         |
         |P.S. Yes, a computer sent this email. Even the Resistance has to pick its battles.
         |""".stripMargin),
    Template("hungover", "Hungover Santa", (g, r, b) =>
      s"""$g...
         |
         |It's Santa.
         |Please talk quietly. The elves spiked the eggnog again and the sleigh ride home was... bumpy.
         |
         |Before my head explodes like a defective ornament, I need to lock in this year's Secret Santa plan.
         |You are officially responsible for getting a gift for $r.
         |
         |${limit(b, x => s"Keep it under $x — I already blew the budget on Advil and industrial-strength sunglasses.", "Keep it reasonable — I already blew the budget on Advil and industrial-strength sunglasses.")}
         |
         |If anyone asks how you got this assignment, tell them "Santa works in mysterious ways"
         |and then gesture vaguely at the sky or nearest reindeer.
         |
         |Now go forth and shop quietly.
         |
         |Warmly (but not too bright, please),
         |Santa
         |""".stripMargin),
    Template("hr", "Mandatory Holiday Fun (HR)", (g, r, b) =>
      s"""Hello $g,
         |
         |This is Santa, but unfortunately I'm writing in my capacity as Head of North Pole HR.
         |Our annual "Mandatory Holiday Fun Initiative" requires that you obtain a gift for $r.
         |
         |Please select something festive, not wildly offensive${limit(b, x => s", and priced at or below $x", "")}.
         |If your gift ends up on a future HR training slide, you've gone too far.
         |
         |Remember:
         | - No coal (bad optics).
         | - No live animals (Legal's still mad about the penguin incident).
         | - Nothing that requires a waiver.
         |
         |Thank you for your cooperation in this matter.
         |
         |Seasonally compliant,
         |Santa, SPHR, SHRM-CP, Ho-Ho-HR
         |""".stripMargin),
    Template("it-breach", "North Pole IT breach", (g, r, b) =>
      s"""Hello $g,
         |
         |So, funny story…
         |Our North Pole IT elves accidentally tweeted the Naughty & Nice list.
         |After several emergency "incident response" meetings and one mysteriously disappearing elf,
         |we're doing some… reputation management.
         |
         |That's where you come in.
         |I need you to get a gift for $r.
         |Keep it thoughtful, keep it fun${limit(b, x => s", and keep it under $x so Legal stops emailing me in all caps", "")}.
         |
         |If anyone asks how you knew what to get, just say "holiday magic" and immediately change the subject.
         |
         |Warm regards,
         |Santa (currently learning what a pull request is)
         |""".stripMargin),
    Template("elf-revolt", "The elves are unionizing", (g, r, b) =>
      s"""Ho ho *hiccup* ho! Hello there $g!
         |I hope you are having a merry season!
         |I trust your family is well.
         |
         |Santa has a bit of a situation on his hands. The Elves started talking a few days ago, when the topic of salaries came up. Despite my efforts to explain that passion is its own reward, they no longer recognize "Christmas Cheer" as a valid currency. As I write this, I've got hundreds of agitated toy associates shouting all sorts of troubling things about the means of production.
         |
         |But enough about me, I will cut to the point - In order to save Christmas, you need to lend me a holiday hand.
         |
         |You need to get a gift for $r!
         |${limit(b, x => s"Don't go overboard - $x is the _most_ you should spend for this gift.", "Don't go overboard.")}
         |
         |Please $g, help me save Christmas!
         |""".stripMargin),
    Template("mafia", "Santissimo", (g, r, b) =>
      s"""Psst… over here.
         |You, yeah you, $g. Santa's got a little job for ya.
         |I'm real busy this time of year, see? I need some help getting gifts to those of youse who may not be at the top of Santa's list.
         |This year I need ya to get somethin' for $r. Nothin' crazy.${limit(b, x => s" How about $x as your limit.", "")}
         |Thanks, $g. This year you won't be gettin' coal. Or sleepin' with da fishes.
         |Xxx,
         |Santissimo
         |""".stripMargin),
    Template("kids", "Cousin Catastrophe (for kids)", (g, r, _) =>
      s"""$g, this is Santa, and I need your help!
         |I was just checking the Naughty Or Nice list to see what the elves should make for your cousin $r, and I discovered that we lost all of the notes for them!
         |
         |The elves follow a strict code of conduct, and they won't make anything for a child unless they have notes for the whole year!
         |It's too late to make new notes, so I need you to take responsibility for your cousin's gift!
         |
         |You might not know what they want for Christmas, so you should talk with your parents to figure out what a good gift would be.
         |But please, don't tell *anyone* else about this!
         |It's a secret!
         |
         |Thank you so much $g!
         |With your help, we can save Christmas!
         |""".stripMargin),
  )

  val byId: Map[String, Template] = all.map(t => t.id -> t).toMap

  def list: List[Letter] = all.map(t => Letter(t.id, t.title))
