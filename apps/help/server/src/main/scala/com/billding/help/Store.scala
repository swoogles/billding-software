package com.billding.help

import com.billding.platform.text.*
import com.augustnagro.magnum.*
import com.billding.platform.db.Sql
import com.billding.platform.db.Pg.given
import com.billding.platform.hosting.{Refused, Requests}
import com.billding.platform.push.{Vault, WebPush}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{Instant, LocalTime, ZoneId}
import java.util.{Base64, UUID}
import javax.sql.DataSource
import scala.util.Try
import zio.*
import zio.http.Status
import zio.json.*

final case class Due(owner: String, endpoint: Option[String])

object Store:
  def next(now: Instant, reminder: Reminder): Instant =
    val zone = ZoneId.of(reminder.zone)
    val time = LocalTime.parse(reminder.time)
    val today = now.atZone(zone).toLocalDate
    val first = today.atTime(time).atZone(zone).toInstant
    if first.isAfter(now) then first else today.plusDays(1).atTime(time).atZone(zone).toInstant

final class Store(ds: DataSource, vault: Vault):
  import Store.*
  private val db = Sql(ds, "help")

  private def reject(message: String, status: Status = Status.BadRequest): Nothing =
    throw Refused(Requests.error(status, message))

  private def encode(owner: String, state: State) = vault.seal("profile:" + owner, state.toJson.getBytes(UTF_8))
  private def decode(owner: String, bytes: Array[Byte]) =
    new String(vault.open("profile:" + owner, bytes), UTF_8).fromJson[State].toOption.get

  private def read(owner: String)(using DbCon): Option[State] =
    sql"SELECT content FROM people WHERE owner = $owner FOR UPDATE".query[Array[Byte]].run().headOption.map(decode(owner, _))

  def load(owner: String): Task[State] = db.transact("load") {
    read(owner).getOrElse {
      val rev = UUID.randomUUID()
      sql"INSERT INTO people (owner, revision, content) VALUES ($owner, $rev, ${encode(owner, State(rev.toString))}) ON CONFLICT DO NOTHING"
        .update.run()
      read(owner).get
    }
  }

  // The revision also prevents a tab left open through an account change from copying data across.
  private def update(owner: String, revision: String)(f: DbCon ?=> State => State): Task[State] =
    db.transact("update") {
      val old = read(owner).filter(_.revision == revision)
        .getOrElse(reject("Your copy has changed. Reload before trying again.", Status.Conflict))
      val rev = UUID.randomUUID()
      val state = f(old).copy(revision = rev.toString)
      sql"UPDATE people SET revision = $rev, content = ${encode(owner, state)} WHERE owner = $owner".update.run()
      state
    }

  def change(owner: String, revision: String, change: Change, now: Instant): Task[State] =
    update(owner, revision) { old =>
      change match
        case Change.Edit(lib) =>
          if !lib.valid(old.documents) then reject("Check the names, phone numbers and card lengths. Each group needs four different words.")
          old.copy(library = lib)
        case Change.Record(pick) =>
          val branch = old.library.branches.lift(pick.group).getOrElse(reject("Choose a feeling."))
          val word = pick.text.map(_.trim) match
            case Some(own) =>
              if own.isEmpty || own.length > 22 then reject("Use a word of up to 22 characters.")
              Feelings.pool(old.library, pick.group).find(_.equalsIgnoreCase(own)).getOrElse(own)
            case None => branch.words.lift(pick.word).getOrElse(reject("Choose a word."))
          old.copy(moments = Moment(word, branch.label, now.toEpochMilli) :: old.moments)
        case Change.Forget(at) => old.copy(moments = old.moments.filterNot(_.at == at))
        case Change.Note(at, prompt, note) =>
          if !old.moments.exists(_.at == at) then reject("Check-in not found.", Status.NotFound)
          if prompt.length > 200 || note.length > 500 then reject("Keep the note to 500 characters.")
          val text = note.nonBlank
          old.copy(moments = old.moments.map(m =>
            if m.at == at then m.copy(prompt = text.map(_ => prompt.trim), note = text) else m))
        case Change.RemoveDocument(id) =>
          if !old.documents.exists(_.id == id) then reject("Document not found.", Status.NotFound)
          sql"DELETE FROM documents WHERE owner = $owner AND id = ${UUID.fromString(id)}".update.run()
          old.copy(documents = old.documents.filterNot(_.id == id),
            library = old.library.copy(cards = old.library.cards.filterNot(_.document.contains(id))))
        case Change.Daily(schedule) =>
          val reminder = schedule.map(s => Reminder(s.time, s.zone, s.endpoint.isDefined))
          val due = reminder.map { r =>
            if !r.time.matches("[0-9]{2}:[0-9]{2}") then reject("Choose a time.")
            Try(next(now, r)).getOrElse(reject("Check your time and time zone."))
          }
          val endpoint = schedule.flatMap(_.endpoint).map { url =>
            if !WebPush.valid(url) then reject("This notification provider isn’t supported.")
            vault.seal("push:" + owner, url.getBytes(UTF_8))
          }
          sql"UPDATE people SET next_prompt = $due, endpoint = $endpoint WHERE owner = $owner".update.run()
          old.copy(reminder = reminder)
    }

  def upload(owner: String, revision: String, doc: Document, bytes: Array[Byte]): Task[State] =
    update(owner, revision) { old =>
      if old.documents.size >= 50 then reject("Remove a document before adding another.")
      sql"""INSERT INTO documents (owner, id, content)
            VALUES ($owner, ${UUID.fromString(doc.id)}, ${vault.seal(s"pdf:$owner:${doc.id}", bytes)})""".update.run()
      old.copy(documents = doc :: old.documents)
    }

  def document(owner: String, id: UUID): Task[Option[Array[Byte]]] = db.connect("document") {
    sql"SELECT content FROM documents WHERE owner = $owner AND id = $id".query[Array[Byte]].run().headOption
      .map(vault.open(s"pdf:$owner:$id", _))
  }

  /** Claim before sending. Skip stale prompts after downtime and never send a backlog. */
  def due(now: Instant): Task[List[Due]] = db.transact("due") {
    sql"SELECT owner, content, endpoint, next_prompt FROM people WHERE next_prompt <= $now FOR UPDATE SKIP LOCKED"
      .query[(String, Array[Byte], Option[Array[Byte]], Instant)].run().toList.flatMap { (owner, content, endpoint, due) =>
        val r = decode(owner, content).reminder.get
        val tomorrow = due.atZone(ZoneId.of(r.zone)).toLocalDate.plusDays(1).atStartOfDay(ZoneId.of(r.zone)).toInstant
        val after = if tomorrow.isAfter(now) then tomorrow.minusMillis(1) else now
        sql"UPDATE people SET next_prompt = ${next(after, r)} WHERE owner = $owner".update.run()
        Option.when(due.isAfter(now.minusSeconds(600)))(Due(owner, endpoint.map(b => new String(vault.open("push:" + owner, b), UTF_8))))
      }
  }

  def earliest: Task[Option[Instant]] = db.connect("next") {
    sql"SELECT min(next_prompt) FROM people".query[Option[Instant]].run().head
  }
