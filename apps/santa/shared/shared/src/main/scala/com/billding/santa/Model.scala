package com.billding.santa

import zio.json.*

/** What the page and the server say to each other. Nothing here ever pairs a giver with their
  * recipient except a person's own assignment (`MyDraw.recipient`), which only they receive.
  */

/** Everything the signed-in person sees on the home page. */
final case class Home(
  email: String,
  /** May start a gift exchange of their own (a grant for the app, or the family group). */
  canStart: Boolean,
  exchanges: List[ExchangeView],
) derives JsonCodec

final case class ExchangeView(
  id: String,
  name: String,
  budget: String,
  /** They run it: members, drawing names, reminders. */
  organizer: Boolean,
  /** The years they were drawn in, newest first. */
  draws: List[MyDraw],
  /** Every year this exchange has drawn names, newest first, whether or not they're in it. */
  seasons: List[Season] = Nil,
  /** This year's progress for everyone in it, read only: names and done-or-not, no email
    * addresses, no wish lists, and never who has whom.
    */
  board: Option[DrawStatus] = None,
) derives JsonCodec

/** One year's Secret Santa: from the day names were drawn to Christmas Day. Nothing about who has
  * whom, so everyone in the exchange may see it.
  */
final case class Season(
  year: Int,
  /** When names were drawn, as 2026-12-02. */
  startedOn: String,
  /** Christmas Day, as 2026-12-25. */
  endsOn: String,
  /** Days until Christmas; 0 on the day and after. */
  daysLeft: Int,
  /** Until the end of Christmas Day: wishes, gifts and reminders are open. */
  active: Boolean,
  /** The signed-in person was drawn in it (as giver or receiver). */
  youreIn: Boolean = true,
) derives JsonCodec

/** The organizer writing someone's wish list for them. */
final case class WishesFor(email: String, wishes: String) derives JsonCodec

/** Gives `from`'s place in the exchange (and its draws, wishes and rules) to `to`. */
final case class ChangeEmail(from: String, to: String) derives JsonCodec

/** One year's draw, from the signed-in person's side. */
final case class MyDraw(
  id: String,
  year: Int,
  budget: String,
  /** Who they give to. None if they weren't in this draw as a giver. */
  recipient: Option[Recipient],
  bought: Boolean,
  /** Their own wish list for this year, if they're receiving. */
  myWishes: Option[String],
  receiving: Boolean,
  season: Option[Season] = None,
) derives JsonCodec

final case class Recipient(name: String, wishes: Option[String], wishesUpdatedAt: Option[String]) derives JsonCodec

final case class SaveWishes(wishes: String) derives JsonCodec

/** What saving a wish list did: nothing (it was the same), or saved, and whether their Santa was
  * emailed about it (not when the list is now empty, nor twice within an hour).
  */
final case class WishesSaved(changed: Boolean, santaTold: Boolean) derives JsonCodec
final case class SaveBought(bought: Boolean) derives JsonCodec
final case class NewExchange(name: String, budget: String) derives JsonCodec
final case class Created(id: String) derives JsonCodec

/** The organizer's page: never who gives to whom. */
final case class Organizer(
  id: String,
  name: String,
  budget: String,
  members: List[Member],
  draws: List[DrawStatus],
  letters: List[Letter],
  /** Whether the server can send email at all. */
  canSend: Boolean,
  thisYear: Int,
  /** People who mustn't draw each other, as the organizer set them. */
  neverPairs: List[NeverPair] = Nil,
  /** The year whose pairs this year's draw avoids (by default), if there is one. Never its pairs. */
  lastYear: Option[Int] = None,
) derives JsonCodec

/** `giver` won't draw `receiver` (emails). Both ways is two of these. */
final case class NeverPair(giver: String, receiver: String) derives JsonCodec
final case class SaveNeverPairs(pairs: List[NeverPair]) derives JsonCodec

final case class Member(name: String, email: String, household: String) derives JsonCodec

/** A year's draw: how far each person has got, without saying who has whom. */
final case class DrawStatus(id: String, year: Int, letter: String, people: List[PersonStatus], season: Option[Season] = None) derives JsonCodec

final case class PersonStatus(
  name: String,
  email: String,
  /** Their assignment email has gone out. */
  emailed: Boolean,
  /** They've written a wish list. */
  hasWishes: Boolean,
  /** They've marked their gift as bought. */
  bought: Boolean,
  /** Their wish list, so the organizer can fill it in for them (e.g. copied from a group chat). */
  wishes: Option[String] = None,
) derives JsonCodec

final case class Letter(id: String, title: String) derives JsonCodec

/** The members, one per line: `name, email, household`. */
final case class SaveMembers(lines: String) derives JsonCodec
final case class MembersSaved(members: List[Member], problems: List[String]) derives JsonCodec

final case class SaveExchange(name: String, budget: String) derives JsonCodec

/** A practice draw: drawn, shown, thrown away. The real one is drawn fresh. */
final case class Practice(letter: String, avoidLastYear: Boolean = true) derives JsonCodec
final case class PracticeResult(pairs: List[PracticePair], sampleLetter: String) derives JsonCodec
final case class PracticePair(giver: String, receiver: String) derives JsonCodec

/** The real draw. `confirm` must be the exchange's name, typed, so it never goes out by a slip. */
final case class StartDraw(year: Int, letter: String, confirm: String, avoidLastYear: Boolean = true) derives JsonCodec

/** Emails everyone who is behind: no wish list yet, or a recipient's list in and nothing bought. */
final case class Remind(confirm: Boolean) derives JsonCodec
final case class Reminded(sent: Int, skipped: Int) derives JsonCodec

final case class Ok(ok: Boolean = true) derives JsonCodec
