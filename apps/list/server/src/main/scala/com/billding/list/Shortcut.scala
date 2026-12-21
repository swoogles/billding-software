package com.billding.list

import com.billding.platform.db.Sql
import zio.*

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import javax.sql.DataSource
import scala.util.matching.Regex

/** Siri & Shortcuts: each person's Shortcut key, for `POST /shortcut/add` from an iOS Shortcut,
  * which can't do the cookie sign-in.
  *
  *   - A key is "list_" and 32 random bytes, base64url. Only its SHA-256 (base64url) is kept, so
  *     it's shown once, when made; making a new one replaces the old, Turn off key deletes it.
  *   - The key can only add items: `/shortcut/add` is the one route that reads it, and nothing
  *     else accepts it (every other route wants the gate's signed-in identity).
  */
final class ShortcutKeys(ds: DataSource):
  private val db = Sql(ds, "list")

  /** A new key for `email`, replacing any old one. The key itself is never stored. */
  def make(email: String): Task[String] =
    val key = ShortcutKeys.newKey()
    db("shortcut-make") { c =>
      val s = c.prepareStatement(
        """INSERT INTO shortcut_keys (email, key_hash) VALUES (?, ?)
          |ON CONFLICT (email) DO UPDATE SET key_hash = EXCLUDED.key_hash, created_at = now(), used_at = NULL""".stripMargin
      )
      s.setString(1, email); s.setString(2, ShortcutKeys.hash(key))
      s.executeUpdate()
      key
    }

  /** When `email`'s key was made, if they have one. */
  def made(email: String): Task[Option[java.time.Instant]] =
    db("shortcut-status") { c =>
      val s = c.prepareStatement("SELECT created_at FROM shortcut_keys WHERE email = ?")
      s.setString(1, email)
      val rs = s.executeQuery()
      Option.when(rs.next())(rs.getTimestamp(1).toInstant)
    }

  def revoke(email: String): Task[Unit] =
    db("shortcut-revoke") { c =>
      val s = c.prepareStatement("DELETE FROM shortcut_keys WHERE email = ?")
      s.setString(1, email)
      s.executeUpdate()
      ()
    }

  /** Whose key this is, if it's a live one; notes when it was used. The lookup is by hash (a
    * key's SHA-256 says nothing about other keys), and the stored hash is compared again in
    * constant time.
    */
  def owner(key: String): Task[Option[String]] =
    val h = ShortcutKeys.hash(key)
    db("shortcut-find") { c =>
      val s = c.prepareStatement("UPDATE shortcut_keys SET used_at = now() WHERE key_hash = ? RETURNING email, key_hash")
      s.setString(1, h)
      val rs = s.executeQuery()
      if rs.next() && MessageDigest.isEqual(rs.getString(2).getBytes(UTF_8), h.getBytes(UTF_8)) then Some(rs.getString(1))
      else None
    }

object ShortcutKeys:
  private val random = SecureRandom()
  private val b64    = Base64.getUrlEncoder.withoutPadding

  val Prefix = "list_"

  def newKey(): String =
    val bytes = new Array[Byte](32)
    random.nextBytes(bytes)
    Prefix + b64.encodeToString(bytes)

  def hash(key: String): String = b64.encodeToString(MessageDigest.getInstance("SHA-256").digest(key.getBytes(UTF_8)))

  /** What a key looks like, so anything else is turned away before the database. */
  def wellFormed(key: String): Boolean = key.startsWith(Prefix) && key.length == Prefix.length + 43 && key.drop(Prefix.length).matches("[A-Za-z0-9_-]+")

/** At most `max` adds a minute per key: enough for anyone talking, not for a script gone wrong. */
final class ShortcutLimit(max: Int, window: Duration, hits: Ref[Map[String, List[Long]]]):
  /** Whether this use (by the key's hash) is allowed; an allowed use is counted. */
  def allow(keyHash: String): UIO[Boolean] =
    Clock.currentTime(java.util.concurrent.TimeUnit.MILLISECONDS).flatMap { now =>
      val since = now - window.toMillis
      hits.modify { all =>
        val recent = all.getOrElse(keyHash, Nil).filter(_ > since)
        val ok     = recent.size < max
        // Forget keys that have gone quiet, so the map stays small.
        val kept = all.view.mapValues(_.filter(_ > since)).filter(_._2.nonEmpty).toMap
        (ok, kept.updated(keyHash, if ok then now :: recent else recent))
      }
    }

object ShortcutLimit:
  def make(max: Int = 30, window: Duration = 1.minute): UIO[ShortcutLimit] =
    Ref.make(Map.empty[String, List[Long]]).map(ShortcutLimit(max, window, _))

  /** One made outside an effect, for a default argument. */
  def fresh(max: Int = 30, window: Duration = 1.minute): ShortcutLimit =
    Unsafe.unsafe(implicit u => ShortcutLimit(max, window, Ref.unsafe.make(Map.empty[String, List[Long]])))

/** How a Shortcut's text becomes items.
  *
  * The rule:
  *   - Commas and new lines always part items, as in the add bar.
  *   - Spoken text (no new lines) also parts on the word "and": "milk and eggs" is two items,
  *     "milk, eggs and bread" three. A leading "and" is dropped ("milk, and eggs").
  *   - Text with new lines (a list shared from another app) parts on new lines and commas only,
  *     so "salt and pepper to taste" stays whole there.
  *   - A few foods with "and" in their name stay whole anyway ([[Pairs]]: "mac and cheese",
  *     "half and half", ...). Anything else with "and" in it said aloud is split; type it in the
  *     app instead.
  *   - A trailing full stop (dictation adds one) is dropped.
  */
object Spoken:
  /** "X and Y" foods that are one thing. Longest first, so "macaroni and cheese" wins. */
  val Pairs: List[String] = List(
    "peanut butter and jelly", "bread and butter pickles", "macaroni and cheese", "sweet and sour sauce",
    "salt and vinegar chips", "cookies and cream", "franks and beans", "pork and beans", "mac and cheese",
    "half and half", "sweet and sour", "biscuits and gravy",
  ).sortBy(-_.length)

  private val Glue = "\u0000" // stands in for " and " inside a pair while splitting

  def split(text: String): List[String] =
    val trimmed = text.trim.stripSuffix(".").trim
    val spoken  = !trimmed.exists(c => c == '\n' || c == '\r')
    val pieces  = Api.split(trimmed)
    val parted =
      if !spoken then pieces
      else pieces.flatMap { piece =>
        val glued = Pairs.foldLeft(piece)((p, pair) =>
          s"(?i)\\b${Regex.quote(pair)}\\b".r.replaceAllIn(p, m => Regex.quoteReplacement(m.matched.replaceAll("(?i) and ", Glue)))
        )
        glued.split("(?i)\\s+and\\s+|\\s+&\\s+").toList.map(_.replace(Glue, " and "))
      }
    parted.map(_.trim.replaceFirst("(?i)^(and|&)\\s+", "").stripSuffix(".").trim).filter(_.nonEmpty)

  /** "milk", "milk and eggs", "milk, eggs and bread". */
  def join(names: List[String]): String = names match
    case Nil         => ""
    case one :: Nil  => one
    case _           => names.init.mkString(", ") + " and " + names.last
