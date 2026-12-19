package com.billding.help

import scala.util.hashing.MurmurHash3

/** Public starter vocabulary that keeps check-ins fresh. Every pick is seeded, so the same check-in
  * shows the same choices on every render, while the next check-in (or another day) shows new ones. */
object Feelings:
  /** Extra words for each group, by position: pleasant, uneasy, low, angry. */
  val pools: Vector[Vector[String]] = Vector(
    Vector("Calm", "Hopeful", "Grateful", "Excited", "Content", "Peaceful", "Joyful", "Playful", "Proud", "Curious",
      "Tender", "Relieved", "Inspired", "Loved", "Confident", "Cozy", "Energized", "Amused", "Refreshed", "Connected",
      "Satisfied", "Optimistic", "Light", "Serene", "Brave", "Giddy", "Silly", "Rested", "Focused", "Appreciated",
      "Accomplished", "Delighted", "Free", "Safe", "Warm", "Awed", "Eager", "Generous", "Centered", "Spacious",
      "Mellow", "Bubbly", "Seen", "Lucky", "Alive", "Motivated", "Steady", "Cherished", "Capable", "Unhurried"),
    Vector("Worried", "Unsure", "Overwhelmed", "Restless", "Nervous", "Anxious", "Tense", "Jittery", "Scattered", "Stuck",
      "Insecure", "Self-conscious", "Scared", "Dreading", "Panicky", "Hesitant", "Confused", "Vulnerable", "Exposed", "Distracted",
      "Pressured", "Rushed", "Uncertain", "On edge", "Wired", "Doubtful", "Torn", "Apprehensive", "Awkward", "Embarrassed",
      "Guilty", "Out of place", "Unprepared", "Frazzled", "Antsy", "Spinning", "Second-guessing", "Cautious", "Unmoored", "Off-balance",
      "Fidgety", "Stretched thin", "Behind", "Braced", "Keyed up", "Jumpy", "Preoccupied", "Lost", "Wary", "Rattled"),
    Vector("Sad", "Lonely", "Hurt", "Drained", "Tired", "Empty", "Numb", "Heavy", "Discouraged", "Disappointed",
      "Grieving", "Homesick", "Left out", "Rejected", "Forgotten", "Unmotivated", "Blue", "Gloomy", "Wistful", "Regretful",
      "Ashamed", "Exhausted", "Defeated", "Withdrawn", "Fragile", "Achy", "Burnt out", "Small", "Invisible", "Misunderstood",
      "Melancholy", "Flat", "Sluggish", "Nostalgic", "Longing", "Bored", "Apathetic", "Low", "Weary", "Tearful",
      "Isolated", "Unwanted", "Worn out", "Raw", "Hollow", "Disconnected", "Helpless", "Bruised", "Foggy", "Sorry"),
    Vector("Frustrated", "Irritated", "Resentful", "Furious", "Annoyed", "Impatient", "Bitter", "Jealous", "Envious", "Betrayed",
      "Disrespected", "Defensive", "Fed up", "Grumpy", "Cranky", "Indignant", "Provoked", "Offended", "Hostile", "Exasperated",
      "Agitated", "Outraged", "Spiteful", "Cheated", "Controlled", "Smothered", "Ignored", "Dismissed", "Used", "Stubborn",
      "Critical", "Judgmental", "Prickly", "Touchy", "Boiling", "Seething", "Snappy", "Testy", "Disgusted", "Contemptuous",
      "Righteous", "Protective", "Wronged", "Bristling", "Sore", "Blocked", "Restrained", "Overruled", "Taken for granted", "Heated"),
  )

  /** Other names for a group whose label is still the starter label. Custom labels never rotate. */
  private val names: Vector[Vector[String]] = Vector(
    Vector("Good", "Bright", "Light", "Warm", "Open", "Glad", "Sunny", "Easy"),
    Vector("Uneasy", "On edge", "Unsettled", "Wobbly", "Tense", "Jumpy", "Knotted", "Buzzing"),
    Vector("Down", "Heavy", "Low", "Gray", "Blue", "Sinking", "Quiet", "Dim"),
    Vector("Angry", "Hot", "Prickly", "Stormy", "Sharp", "Fired up", "Steaming", "Spiky"),
  )

  private val openings = Vector(
    "How are you feeling?", "What’s the weather inside right now?", "Where are you landing today?",
    "What’s here right now?", "What’s moving through you?", "How’s your heart doing?",
    "What does right now feel like?", "Which way is today leaning?", "What would you name this moment?",
    "Pause. What’s underneath?", "How is your body holding today?", "What’s the loudest feeling?",
    "What’s the quietest feeling you can notice?", "If a friend asked, what would you honestly say?",
    "What showed up first when you stopped?", "What’s the tone of this hour?", "Take a breath. What’s there?",
    "What are you carrying right now?", "How’s the inside matching the outside?", "What would your face say if no one was looking?",
    "Which direction is the wind blowing?", "Before the next thing, how are you?",
  )

  private val nudges = Vector(
    "Pick the closest one.", "No wrong answers.", "Go with your first instinct.", "Close enough is good enough.",
    "Trust the first pull.", "Mixed counts. Pick the strongest.", "You can change your mind next time.",
  )

  private val narrowers = Vector(
    "Which word fits best?", "Which one is closest?", "Which is truest right now?", "Which one tugs at you?",
    "Pick the word that lands.", "Which would you say out loud?", "Which one is in the room?",
    "Which one would you underline?", "Which word has the most weight?",
  )

  private val anyPrompts = Vector(
    "Where in your body do you notice feeling {word}?", "When did {word} first show up today?",
    "What is {word} trying to tell you?", "If {word} had a color, what would it be?",
    "What would make the next hour 10% easier?", "Who would understand this without you explaining?",
    "What does feeling {word} want from you right now?", "Is {word} about now, or about something older?",
    "What’s one small kindness you could offer yourself?", "If this feeling were weather, what’s the forecast?",
    "What did you need earlier that you didn’t get?", "Finish the sentence: I feel {word} because…",
    "What would you tell a friend who felt {word}?", "From a whisper to a shout, how loud is it?",
    "What’s one thing that’s true and steady right now?", "What are you hoping happens next?",
    "Name one sound, smell or sight around you right now.", "Is there another word underneath {word}?",
    "What would you like to remember about today?", "What’s changed since your last check-in?",
    "If {word} were sitting in the room, where would it sit?", "What do you want more of? Less of?",
    "What’s one thing you can let stay unfinished?", "What story are you telling yourself right now?",
    "What would future-you thank you for doing next?", "What’s a song that matches this?",
    "If you had a free hour right now, how would you spend it?", "What’s the smallest next step?",
  )

  private val groupPrompts = Vector(
    Vector("What helped you get here?", "Who could you share feeling {word} with?",
      "How could you make room for more of this?", "What do you want to thank yourself for?",
      "What does feeling {word} make possible today?", "What’s something small you’d like to savor?",
      "Where did this good feeling come from?", "What would it look like to celebrate this a little?",
      "What’s working right now that you could keep?", "Name one person who’d be glad to hear this.",
      "How would you bottle this for a harder day?", "What are you looking forward to?"),
    Vector("What’s the worst case, and how would you handle it?", "What’s in your control right now? What isn’t?",
      "What if you only had to take the very next step?", "What’s one thing you can set down for now?",
      "How long has this been building?", "What would help your shoulders drop an inch?",
      "What question does your mind keep asking?", "Is there something you’re waiting to hear?",
      "What would ‘good enough’ look like today?", "Breathe out longer than you breathe in. What shifts?",
      "What would you do if you weren’t worried about getting it wrong?", "Who could help carry part of this?"),
    Vector("What do you miss?", "What would comfort look like right now?", "Who do you wish were here?",
      "What’s been asking too much of you?", "What’s the gentlest thing you could do next?",
      "When did you last feel a little lighter?", "What would real rest look like?",
      "What would you say to a younger you feeling {word}?", "Is there something you need to grieve?",
      "What’s one tiny thing that could help, even a little?", "What would you want someone to notice about you today?",
      "Can you let {word} just be here for a minute?"),
    Vector("What line got crossed?", "What do you need that you aren’t getting?",
      "What’s under the {word}: hurt, fear, or something else?", "What would you say if there were no consequences?",
      "What would you like to happen instead?", "Is this yours to fix, or yours to let go?",
      "What does your body want to do with this energy?", "What value of yours is being stepped on?",
      "Who needs to hear about this, if anyone?", "What would cool you by one degree?",
      "What would a fair outcome look like?", "What boundary would protect you here?"),
  )

  private def mix(seed: Int, salt: String): Int = MurmurHash3.stringHash(salt, seed) & Int.MaxValue
  private def one[A](items: Vector[A], seed: Int, salt: String): A = items(mix(seed, salt) % items.size)

  /** Changes every check-in and every day, so returning tomorrow without checking in still shows something new. */
  def seed(checkIns: Int, day: Long): Int = MurmurHash3.mix(checkIns * 7919, day.toInt)

  def opening(seed: Int): String = one(openings, seed, "opening")
  def nudge(seed: Int): String = one(nudges, seed, "nudge")
  def narrower(seed: Int): String = one(narrowers, seed, "narrower")

  /** A rotating name for a starter group; a group the person renamed keeps its own name. */
  def name(group: Int, label: String, seed: Int): String =
    names.lift(group).filter(_.head == label).fold(label)(alts => one(alts, seed, "name" + group))

  /** Every word offered for a group: the person's own words first, then the starter pool. */
  def pool(library: Library, group: Int): Vector[String] =
    (library.branches.lift(group).fold(Nil)(_.words) ++ pools.lift(group).getOrElse(Vector.empty))
      .toVector.distinctBy(_.trim.toLowerCase)

  /** `n` words for a group, keeping at least one of the person's own words and avoiding recent picks. */
  def sample(library: Library, group: Int, seed: Int, recent: Set[String], n: Int = 6): Vector[String] =
    val seen = recent.map(_.toLowerCase)
    def order(ws: Seq[String], salt: String) =
      ws.sortBy(w => (seen(w.toLowerCase), mix(seed, salt + w.toLowerCase))).toVector
    val own = order(library.branches.lift(group).fold(Nil)(_.words), "own").take(1)
    val rest = order(pool(library, group).filterNot(w => own.exists(_.equalsIgnoreCase(w))), "pool")
    order(own ++ rest.take(n - own.size), "show")

  /** A reflection question to sit with after saving. */
  def prompt(group: Int, word: String, seed: Int): String =
    val choices = anyPrompts ++ groupPrompts.lift(group).getOrElse(Vector.empty)
    one(choices, seed, "prompt" + word.toLowerCase).replace("{word}", word.toLowerCase)
