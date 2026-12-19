package com.billding.help

import com.billding.platform.db.Sql
import com.billding.platform.hosting.{Refused, Requests}
import java.nio.charset.StandardCharsets.UTF_8
import java.security.SecureRandom
import java.sql.{Connection, PreparedStatement, Timestamp}
import java.time.{Instant, LocalTime, ZoneId}
import java.util.{Base64, UUID}
import javax.crypto.Cipher
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}
import javax.sql.DataSource
import scala.util.{Try, Using}
import zio.*
import zio.http.Status
import zio.json.*

/** Bind each ciphertext to its owner and purpose. The key lives outside Postgres. */
final class Vault(key: Array[Byte]):
  require(key.length == 32)
  private val secret = SecretKeySpec(key, "AES")
  private val random = SecureRandom()

  private def cipher(mode: Int, label: String, iv: Array[Byte]) =
    val c = Cipher.getInstance("AES/GCM/NoPadding")
    c.init(mode, secret, GCMParameterSpec(128, iv))
    c.updateAAD(label.getBytes(UTF_8))
    c

  def seal(label: String, data: Array[Byte]): Array[Byte] =
    val iv = new Array[Byte](12)
    random.nextBytes(iv)
    iv ++ cipher(Cipher.ENCRYPT_MODE, label, iv).doFinal(data)

  def open(label: String, data: Array[Byte]): Array[Byte] =
    cipher(Cipher.DECRYPT_MODE, label, data.take(12)).doFinal(data.drop(12))

final case class Due(owner: String, endpoint: Option[String])

object Store:
  def next(now: Instant, reminder: Reminder): Instant =
    val zone = ZoneId.of(reminder.zone)
    val time = LocalTime.parse(reminder.time)
    val today = now.atZone(zone).toLocalDate
    val first = today.atTime(time).atZone(zone).toInstant
    if first.isAfter(now) then first else today.plusDays(1).atTime(time).atZone(zone).toInstant

  def statement[A](c: Connection, sql: String, args: Any*)(run: PreparedStatement => A): A =
    Using.resource(c.prepareStatement(sql)) { p =>
      args.zipWithIndex.foreach((a, i) => p.setObject(i + 1, a))
      run(p)
    }

final class Store(ds: DataSource, vault: Vault):
  import Store.*
  private val db = Sql(ds, "help")

  private def reject(message: String, status: Status = Status.BadRequest): Nothing =
    throw Refused(Requests.error(status, message))

  private def encode(owner: String, state: State) = vault.seal("profile:" + owner, state.toJson.getBytes(UTF_8))
  private def decode(owner: String, bytes: Array[Byte]) =
    new String(vault.open("profile:" + owner, bytes), UTF_8).fromJson[State].toOption.get

  private def read(c: Connection, owner: String): Option[State] =
    statement(c, "SELECT content FROM people WHERE owner=? FOR UPDATE", owner) { p =>
      val rs = p.executeQuery()
      Option.when(rs.next())(decode(owner, rs.getBytes(1)))
    }

  def load(owner: String): Task[State] = db.tx("load") { c =>
    read(c, owner).getOrElse {
      val rev = UUID.randomUUID()
      statement(c, "INSERT INTO people(owner,revision,content) VALUES(?,?,?) ON CONFLICT DO NOTHING",
        owner, rev, encode(owner, State(rev.toString)))(_.executeUpdate())
      read(c, owner).get
    }
  }

  // The revision also prevents a tab left open through an account change from copying data across.
  private def update(owner: String, revision: String)(f: (Connection, State) => State): Task[State] =
    db.tx("update") { c =>
      val old = read(c, owner).filter(_.revision == revision)
        .getOrElse(reject("Your copy has changed. Reload before trying again.", Status.Conflict))
      val rev = UUID.randomUUID()
      val state = f(c, old).copy(revision = rev.toString)
      statement(c, "UPDATE people SET revision=?,content=? WHERE owner=?", rev, encode(owner, state), owner)(_.executeUpdate())
      state
    }

  def change(owner: String, revision: String, change: Change, now: Instant): Task[State] =
    update(owner, revision) { (c, old) =>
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
          val text = Option(note.trim).filter(_.nonEmpty)
          old.copy(moments = old.moments.map(m =>
            if m.at == at then m.copy(prompt = text.map(_ => prompt.trim), note = text) else m))
        case Change.RemoveDocument(id) =>
          if !old.documents.exists(_.id == id) then reject("Document not found.", Status.NotFound)
          statement(c, "DELETE FROM documents WHERE owner=? AND id=?", owner, UUID.fromString(id))(_.executeUpdate())
          old.copy(documents = old.documents.filterNot(_.id == id),
            library = old.library.copy(cards = old.library.cards.filterNot(_.document.contains(id))))
        case Change.Daily(schedule) =>
          val reminder = schedule.map(s => Reminder(s.time, s.zone, s.endpoint.isDefined))
          val due = reminder.map { r =>
            if !r.time.matches("[0-9]{2}:[0-9]{2}") then reject("Choose a time.")
            Try(Timestamp.from(next(now, r))).getOrElse(reject("Check your time and time zone."))
          }
          val endpoint = schedule.flatMap(_.endpoint).map { url =>
            if !Push.valid(url) then reject("This notification provider isn’t supported.")
            vault.seal("push:" + owner, url.getBytes(UTF_8))
          }
          statement(c, "UPDATE people SET next_prompt=?,endpoint=? WHERE owner=?", due.orNull, endpoint.orNull, owner)(_.executeUpdate())
          old.copy(reminder = reminder)
    }

  def upload(owner: String, revision: String, doc: Document, bytes: Array[Byte]): Task[State] =
    update(owner, revision) { (c, old) =>
      if old.documents.size >= 50 then reject("Remove a document before adding another.")
      statement(c, "INSERT INTO documents(owner,id,content) VALUES(?,?,?)",
        owner, UUID.fromString(doc.id), vault.seal(s"pdf:$owner:${doc.id}", bytes))(_.executeUpdate())
      old.copy(documents = doc :: old.documents)
    }

  def document(owner: String, id: UUID): Task[Option[Array[Byte]]] = db("document") { c =>
    statement(c, "SELECT content FROM documents WHERE owner=? AND id=?", owner, id) { p =>
      val rs = p.executeQuery()
      Option.when(rs.next())(vault.open(s"pdf:$owner:$id", rs.getBytes(1)))
    }
  }

  /** Claim before sending. Skip stale prompts after downtime and never send a backlog. */
  def due(now: Instant): Task[List[Due]] = db.tx("due") { c =>
    statement(c, "SELECT owner,content,endpoint,next_prompt FROM people WHERE next_prompt<=? FOR UPDATE SKIP LOCKED",
      Timestamp.from(now)) { p =>
      val rs = p.executeQuery()
      val result = List.newBuilder[Due]
      while rs.next() do
        val owner = rs.getString(1)
        val r = decode(owner, rs.getBytes(2)).reminder.get
        val due = rs.getTimestamp(4).toInstant
        val tomorrow = due.atZone(ZoneId.of(r.zone)).toLocalDate.plusDays(1).atStartOfDay(ZoneId.of(r.zone)).toInstant
        val after = if tomorrow.isAfter(now) then tomorrow.minusMillis(1) else now
        statement(c, "UPDATE people SET next_prompt=? WHERE owner=?", Timestamp.from(next(after, r)), owner)(_.executeUpdate())
        if due.isAfter(now.minusSeconds(600)) then
          result += Due(owner, Option(rs.getBytes(3)).map(b => new String(vault.open("push:" + owner, b), UTF_8)))
      result.result()
    }
  }

  def earliest: Task[Option[Instant]] = db("next") { c =>
    statement(c, "SELECT min(next_prompt) FROM people") { p =>
      val rs = p.executeQuery()
      rs.next()
      Option(rs.getTimestamp(1)).map(_.toInstant)
    }
  }
