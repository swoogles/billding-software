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
  batteryPercent: Option[Int] = None,
  charging: Option[Boolean] = None,
  width: Option[Int] = None,
  height: Option[Int] = None,
):
  def view: DeviceView =
    DeviceView(friendlyId, model, firmware, claimedBy.isDefined, lastSeen.map(_.toString), batteryVolts, wifiRssi, showing,
      batteryPercent, charging, width, height)

/** What a display says about itself on each wake (its headers). */
final case class Report(
  batteryVolts: Option[Double],
  wifiRssi: Option[Int],
  firmware: Option[String],
  batteryPercent: Option[Int] = None,
  charging: Option[Boolean] = None,
  size: Option[(Int, Int)] = None,
)

object Report:
  /** A LiPo cell's resting voltage against charge left, for displays that only send the voltage
    * (the OG). Rough, so the page says "about".
    */
  private val Curve = List(
    3.27 -> 0, 3.61 -> 5, 3.69 -> 10, 3.71 -> 15, 3.73 -> 20, 3.75 -> 25, 3.77 -> 30, 3.79 -> 35, 3.80 -> 40,
    3.82 -> 45, 3.84 -> 50, 3.85 -> 55, 3.87 -> 60, 3.91 -> 65, 3.95 -> 70, 3.98 -> 75, 4.02 -> 80, 4.08 -> 85,
    4.11 -> 90, 4.15 -> 95, 4.20 -> 100,
  )

  def percentFromVolts(v: Double): Int =
    if v <= Curve.head._1 then 0
    else if v >= Curve.last._1 then 100
    else
      val ((v0, p0), (v1, p1)) = Curve.zip(Curve.tail).find((lo, hi) => v >= lo._1 && v <= hi._1).get
      math.round(p0 + (p1 - p0) * (v - v0) / (v1 - v0)).toInt

  /** A screen size the firmware sent, if it's a believable one. */
  def size(width: Option[String], height: Option[String]): Option[(Int, Int)] =
    for
      w <- width.flatMap(_.toIntOption) if w >= 100 && w <= 4000
      h <- height.flatMap(_.toIntOption) if h >= 100 && h <= 4000
    yield (w, h)

  /** Reads a wake's headers (`header` looks one up by name). */
  def from(header: String => Option[String]): Report =
    val volts = header("Battery-Voltage").flatMap(_.toDoubleOption).filter(v => v > 0 && v < 10)
    Report(
      batteryVolts = volts,
      wifiRssi = header("RSSI").flatMap(_.toIntOption),
      firmware = header("FW-Version"),
      batteryPercent = header("Percent-Charged").flatMap(_.toDoubleOption).map(p => math.round(p).toInt)
        .filter(p => p >= 0 && p <= 100).orElse(volts.map(percentFromVolts)),
      charging = header("Battery-Charging").map(_ == "1").orElse(header("USB-Connected").map(_ == "true")),
      size = size(header("Width"), header("Height")),
    )

/** Displays and the household's settings, in the `trmnl` schema. */
final class TrmnlStore(ds: DataSource):
  private val db = Sql(ds, "trmnl")

  private val Columns = "mac, api_key, friendly_id, model, firmware, claimed_by, last_seen_at, battery_volts, wifi_rssi, showing, " +
    "battery_percent, charging, width, height"

  private def device(rs: ResultSet): Device =
    def opt[A](a: A): Option[A] = if rs.wasNull() then None else Some(a)
    Device(
      rs.getString(1), rs.getString(2), rs.getString(3), rs.getString(4), rs.getString(5), Option(rs.getString(6)),
      Option(rs.getTimestamp(7)).map(_.toInstant), opt(rs.getDouble(8)), opt(rs.getInt(9)), Option(rs.getString(10)),
      opt(rs.getInt(11)), opt(rs.getBoolean(12)), opt(rs.getInt(13)), opt(rs.getInt(14)),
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
          |  wifi_rssi = coalesce(?, wifi_rssi), firmware = coalesce(?, firmware), showing = ?,
          |  battery_percent = coalesce(?, battery_percent), charging = ?,
          |  width = coalesce(?, width), height = coalesce(?, height) WHERE mac = ?""".stripMargin
      )
      def int(i: Int, v: Option[Int]) = v.fold(u.setNull(i, java.sql.Types.INTEGER))(u.setInt(i, _))
      report.batteryVolts.fold(u.setNull(1, java.sql.Types.DOUBLE))(u.setDouble(1, _))
      int(2, report.wifiRssi)
      u.setString(3, report.firmware.orNull); u.setString(4, showing)
      int(5, report.batteryPercent)
      report.charging.fold(u.setNull(6, java.sql.Types.BOOLEAN))(u.setBoolean(6, _))
      int(7, report.size.map(_._1)); int(8, report.size.map(_._2))
      u.setString(9, mac)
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
