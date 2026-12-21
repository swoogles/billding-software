package com.billding.trmnl

import com.billding.platform.db.Sql
import zio.*
import zio.json.*

import java.security.SecureRandom
import java.sql.{Connection, ResultSet, Timestamp}
import java.time.Instant
import javax.sql.DataSource

/** A display as stored. */
final case class Device(
  mac: String,
  apiKey: String,
  friendlyId: String,
  model: String,
  firmware: String,
  claimedBy: Option[String],
  lastSeen: Option[Instant],
  batteryVolts: Option[Double],
  wifiRssi: Option[Int],
  showing: Option[String],
):
  def view: DeviceView =
    DeviceView(friendlyId, model, firmware, claimedBy.isDefined, lastSeen.map(_.toString), batteryVolts, wifiRssi, showing)

/** What a display says about itself on each wake (its headers). */
final case class Report(batteryVolts: Option[Double], wifiRssi: Option[Int], firmware: Option[String])

/** Displays and the household's settings, in the `trmnl` schema. */
final class TrmnlStore(ds: DataSource):
  private val db = Sql(ds, "trmnl")

  private val Columns = "mac, api_key, friendly_id, model, firmware, claimed_by, last_seen_at, battery_volts, wifi_rssi, showing"

  private def device(rs: ResultSet): Device =
    def opt[A](a: A): Option[A] = if rs.wasNull() then None else Some(a)
    Device(
      rs.getString(1), rs.getString(2), rs.getString(3), rs.getString(4), rs.getString(5), Option(rs.getString(6)),
      Option(rs.getTimestamp(7)).map(_.toInstant), opt(rs.getDouble(8)), opt(rs.getInt(9)), Option(rs.getString(10)),
    )

  private def one(c: Connection, where: String, value: String): Option[Device] =
    val q = c.prepareStatement(s"SELECT $Columns FROM devices WHERE $where = ?")
    q.setString(1, value)
    val rs = q.executeQuery()
    Option.when(rs.next())(device(rs))

  /** The display with this MAC, made on its first setup call with a new key and claim code. */
  def setup(mac: String, model: String, firmware: String): Task[Device] =
    db.tx("setup") { c =>
      one(c, "mac", mac) match
        case Some(d) =>
          val u = c.prepareStatement("UPDATE devices SET model = ?, firmware = ? WHERE mac = ?")
          u.setString(1, model); u.setString(2, firmware); u.setString(3, mac); u.executeUpdate()
          d.copy(model = model, firmware = firmware)
        case None =>
          // Claim codes are short and read off the screen; retry the rare clash.
          val friendly = Iterator.continually(TrmnlStore.code(6)).find(f => one(c, "friendly_id", f).isEmpty).get
          val key = TrmnlStore.code(32)
          val i = c.prepareStatement("INSERT INTO devices (mac, api_key, friendly_id, model, firmware) VALUES (?, ?, ?, ?, ?)")
          i.setString(1, mac); i.setString(2, key); i.setString(3, friendly); i.setString(4, model); i.setString(5, firmware)
          i.executeUpdate()
          Device(mac, key, friendly, model, firmware, None, None, None, None, None)
    }

  def byKey(apiKey: String): Task[Option[Device]] = db("by-key")(one(_, "api_key", apiKey))

  /** Records a wake: when, what it reported and what it was sent. */
  def seen(mac: String, report: Report, showing: String): Task[Unit] =
    db("seen") { c =>
      val u = c.prepareStatement(
        """UPDATE devices SET last_seen_at = now(), battery_volts = coalesce(?, battery_volts),
          |  wifi_rssi = coalesce(?, wifi_rssi), firmware = coalesce(?, firmware), showing = ? WHERE mac = ?""".stripMargin
      )
      report.batteryVolts.fold(u.setNull(1, java.sql.Types.DOUBLE))(u.setDouble(1, _))
      report.wifiRssi.fold(u.setNull(2, java.sql.Types.INTEGER))(u.setInt(2, _))
      u.setString(3, report.firmware.orNull); u.setString(4, showing); u.setString(5, mac)
      u.executeUpdate(): Unit
    }

  /** Claims the unclaimed display showing this code; false when there's none. */
  def claim(friendlyId: String, by: String): Task[Boolean] =
    db("claim") { c =>
      val u = c.prepareStatement("UPDATE devices SET claimed_by = ?, claimed_at = now() WHERE friendly_id = ? AND claimed_by IS NULL")
      u.setString(1, by); u.setString(2, friendlyId.trim.toUpperCase(java.util.Locale.ROOT))
      u.executeUpdate() == 1
    }

  /** Forgets a display: it gets a new code on its next setup. */
  def forget(friendlyId: String): Task[Boolean] =
    db("forget") { c =>
      val d = c.prepareStatement("DELETE FROM devices WHERE friendly_id = ?")
      d.setString(1, friendlyId)
      d.executeUpdate() == 1
    }

  def devices: Task[List[Device]] =
    db("devices") { c =>
      val rs = c.createStatement().executeQuery(s"SELECT $Columns FROM devices ORDER BY created_at")
      Iterator.continually(rs).takeWhile(_.next()).map(device).toList
    }

  def config: Task[Lineup] =
    db("config") { c =>
      val rs = c.createStatement().executeQuery("SELECT config FROM settings WHERE id = 1")
      if rs.next() then rs.getString(1).fromJson[Lineup].getOrElse(Lineup()) else Lineup()
    }

  def saveConfig(config: Lineup, by: String): Task[Unit] =
    db("save-config") { c =>
      val u = c.prepareStatement(
        """INSERT INTO settings (id, config, updated_by) VALUES (1, ?::jsonb, ?)
          |ON CONFLICT (id) DO UPDATE SET config = EXCLUDED.config, updated_by = EXCLUDED.updated_by, updated_at = now()""".stripMargin
      )
      u.setString(1, config.toJson); u.setString(2, by)
      u.executeUpdate(): Unit
    }

  /** Saves the settings and the message's photo (None clears it) together. */
  def saveMessage(config: Lineup, photo: Option[Array[Byte]], by: String): Task[Unit] =
    db.tx("save-message") { c =>
      val u = c.prepareStatement(
        """INSERT INTO settings (id, config, message_photo, updated_by) VALUES (1, ?::jsonb, ?, ?)
          |ON CONFLICT (id) DO UPDATE SET config = EXCLUDED.config, message_photo = EXCLUDED.message_photo,
          |  updated_by = EXCLUDED.updated_by, updated_at = now()""".stripMargin
      )
      u.setString(1, config.toJson); u.setBytes(2, photo.orNull); u.setString(3, by)
      u.executeUpdate(): Unit
    }

  /** The family calendar's iCal address, if one was added. */
  def calendarUrl: Task[Option[String]] =
    db("calendar-url") { c =>
      val rs = c.createStatement().executeQuery("SELECT calendar_url FROM settings WHERE id = 1")
      if rs.next() then Option(rs.getString(1)) else None
    }

  def saveCalendarUrl(url: Option[String], by: String): Task[Unit] =
    config.flatMap { current =>
      db("save-calendar-url") { c =>
        val u = c.prepareStatement(
          """INSERT INTO settings (id, config, calendar_url, updated_by) VALUES (1, ?::jsonb, ?, ?)
            |ON CONFLICT (id) DO UPDATE SET calendar_url = EXCLUDED.calendar_url,
            |  updated_by = EXCLUDED.updated_by, updated_at = now()""".stripMargin
        )
        u.setString(1, current.toJson); u.setString(2, url.orNull); u.setString(3, by)
        u.executeUpdate(): Unit
      }
    }

  def messagePhoto: Task[Option[Array[Byte]]] =
    db("message-photo") { c =>
      val rs = c.createStatement().executeQuery("SELECT message_photo FROM settings WHERE id = 1")
      if rs.next() then Option(rs.getBytes(1)) else None
    }

object TrmnlStore:
  private val random = SecureRandom()
  // No 0/O or 1/I, so a code read off the screen types back right.
  private val Letters = "ABCDEFGHJKLMNPQRSTUVWXYZ23456789"

  def code(n: Int): String = (1 to n).map(_ => Letters.charAt(random.nextInt(Letters.length))).mkString
