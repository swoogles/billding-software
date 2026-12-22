package com.billding.help

import zio.json.*

final case class Branch(label: String, words: List[String]) derives JsonCodec
final case class Friend(name: String, phone: String) derives JsonCodec
final case class Moment(word: String, group: String, at: Long, prompt: Option[String] = None, note: Option[String] = None) derives JsonCodec
final case class Highlight(text: String, group: Option[Int], document: Option[String]) derives JsonCodec
final case class Document(id: String, name: String) derives JsonCodec
final case class Reminder(time: String, zone: String, push: Boolean) derives JsonCodec
final case class Schedule(time: String, zone: String, endpoint: Option[String]) derives JsonCodec
final case class Upload(name: String, base64: String) derives JsonCodec
final case class Imported(state: State, document: Document, excerpts: List[String]) derives JsonCodec

/** Only public starter words live in the app. Each person gets their own editable copy. */
final case class Library(
  branches: List[Branch] = Library.start,
  friends: List[Friend] = Nil,
  cards: List[Highlight] = Nil,
) derives JsonCodec:
  def valid(documents: List[Document]): Boolean =
    def short(s: String, max: Int) = s.trim.nonEmpty && s.length <= max
    def four(words: List[String]) = words.size == 4 && words.forall(short(_, 22)) && words.map(_.trim.toLowerCase).distinct.size == 4
    four(branches.map(_.label)) && branches.forall(b => four(b.words)) &&
      friends.size <= 30 && friends.forall(f => short(f.name, 48) && f.phone.matches("[+]?[0-9]{3,15}")) &&
      cards.size <= 500 && cards.forall(c => short(c.text, 220) && c.group.forall(i => i >= 0 && i < 4) &&
        c.document.forall(id => documents.exists(_.id == id)))

  /** The cards that suit a feeling: its own, or else those for any. */
  def suited(group: Option[Int]): List[Highlight] =
    val exact = cards.filter(_.group == group)
    if group.isEmpty then cards else if exact.nonEmpty then exact else cards.filter(_.group.isEmpty)

  def suggest(group: Option[Int], seed: Int): Option[Highlight] =
    val choices = suited(group)
    Option.when(choices.nonEmpty)(choices((seed & Int.MaxValue) % choices.size))

object Library:
  val start = List(
    Branch("Good", List("Calm", "Hopeful", "Grateful", "Excited")),
    Branch("Uneasy", List("Worried", "Unsure", "Overwhelmed", "Restless")),
    Branch("Down", List("Sad", "Lonely", "Hurt", "Drained")),
    Branch("Angry", List("Frustrated", "Irritated", "Resentful", "Furious")),
  )

final case class State(
  revision: String,
  library: Library = Library(),
  documents: List[Document] = Nil,
  moments: List[Moment] = Nil,
  reminder: Option[Reminder] = None,
) derives JsonCodec

/** `text` names a word from the wider pool or the person's own words; without it `word` indexes the group's four words. */
final case class CheckIn(group: Int, word: Int, text: Option[String] = None) derives JsonCodec

enum Change derives JsonCodec:
  case Edit(library: Library)
  case Record(pick: CheckIn)
  case Forget(at: Long)
  case Note(at: Long, prompt: String, note: String)
  case RemoveDocument(id: String)
  case Daily(schedule: Option[Schedule])
