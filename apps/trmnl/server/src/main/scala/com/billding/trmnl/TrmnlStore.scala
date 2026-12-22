package com.billding.trmnl

import com.augustnagro.magnum.*
import com.billding.platform.db.{Pg, Sql}
import com.billding.platform.db.Pg.given
import zio.*
import zio.json.*

import java.security.SecureRandom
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
) derives DbCodec:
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
  import TrmnlStore.{given, *}

  private val db = Sql(ds, "trmnl")

  private def byMac(mac: String)(using DbCon): Option[Device] =
    sql"SELECT $Columns FROM devices WHERE mac = $mac".query[Device].run().headOption

  private def byCode(friendlyId: String)(using DbCon): Option[Device] =
    sql"SELECT $Columns FROM devices WHERE friendly_id = $friendlyId".query[Device].run().headOption

  /** The display with this MAC, made on its first setup call with a new key and claim code. */
  def setup(mac: String, model: String, firmware: String): Task[Device] =
    db.transact("setup") {
      byMac(mac) match
        case Some(d) =>
          sql"UPDATE devices SET model = $model, firmware = $firmware WHERE mac = $mac".update.run()
          d.copy(model = model, firmware = firmware)
        case None =>
          // Claim codes are short and read off the screen; retry the rare clash.
          val friendly = Iterator.continually(TrmnlStore.code(6)).find(byCode(_).isEmpty).get
          val key = TrmnlStore.code(32)
          sql"INSERT INTO devices (mac, api_key, friendly_id, model, firmware) VALUES ($mac, $key, $friendly, $model, $firmware)".update.run()
          Device(mac, key, friendly, model, firmware, None, None, None, None, None)
    }

  def byKey(apiKey: String): Task[Option[Device]] =
    db.connect("by-key")(sql"SELECT $Columns FROM devices WHERE api_key = $apiKey".query[Device].run().headOption)

  /** Records a wake: when, what it reported and what it was sent. */
  def seen(mac: String, report: Report, showing: String): Task[Unit] =
    db.connect("seen") {
      sql"""UPDATE devices SET last_seen_at = now(), battery_volts = coalesce(${report.batteryVolts}, battery_volts),
              wifi_rssi = coalesce(${report.wifiRssi}, wifi_rssi), firmware = coalesce(${report.firmware}, firmware), showing = $showing,
              battery_percent = coalesce(${report.batteryPercent}, battery_percent), charging = ${report.charging},
              width = coalesce(${report.size.map(_._1)}, width), height = coalesce(${report.size.map(_._2)}, height)
            WHERE mac = $mac""".update.run()
    }.unit

  /** Claims the unclaimed display showing this code; false when there's none. */
  def claim(friendlyId: String, by: String): Task[Boolean] =
    val code = friendlyId.trim.toUpperCase(java.util.Locale.ROOT)
    db.connect("claim") {
      sql"UPDATE devices SET claimed_by = $by, claimed_at = now() WHERE friendly_id = $code AND claimed_by IS NULL".update.run() == 1
    }

  /** Forgets a display: it gets a new code on its next setup. */
  def forget(friendlyId: String): Task[Boolean] =
    db.connect("forget")(sql"DELETE FROM devices WHERE friendly_id = $friendlyId".update.run() == 1)

  def devices: Task[List[Device]] =
    db.connect("devices")(sql"SELECT $Columns FROM devices ORDER BY created_at".query[Device].run().toList)

  /** The settings; saved ones that no longer read (an older shape) count as none. */
  def config: Task[Lineup] =
    db.connect("config") {
      sql"SELECT config::text FROM settings WHERE id = 1".query[String].run().headOption.flatMap(_.fromJson[Lineup].toOption).getOrElse(Lineup())
    }

  def saveConfig(config: Lineup, by: String): Task[Unit] =
    db.connect("save-config") {
      sql"""INSERT INTO settings (id, config, updated_by) VALUES (1, $config, $by)
            ON CONFLICT (id) DO UPDATE SET config = EXCLUDED.config, updated_by = EXCLUDED.updated_by, updated_at = now()""".update.run()
    }.unit

  /** Saves the settings and the message's photo (None clears it) together. */
  def saveMessage(config: Lineup, photo: Option[Array[Byte]], by: String): Task[Unit] =
    db.connect("save-message") {
      sql"""INSERT INTO settings (id, config, message_photo, updated_by) VALUES (1, $config, $photo, $by)
            ON CONFLICT (id) DO UPDATE SET config = EXCLUDED.config, message_photo = EXCLUDED.message_photo,
              updated_by = EXCLUDED.updated_by, updated_at = now()""".update.run()
    }.unit

  /** The family calendar's iCal address, if one was added. */
  def calendarUrl: Task[Option[String]] =
    db.connect("calendar-url")(sql"SELECT calendar_url FROM settings WHERE id = 1".query[Option[String]].run().headOption.flatten)

  def saveCalendarUrl(url: Option[String], by: String): Task[Unit] =
    config.flatMap { current =>
      db.connect("save-calendar-url") {
        sql"""INSERT INTO settings (id, config, calendar_url, updated_by) VALUES (1, $current, $url, $by)
              ON CONFLICT (id) DO UPDATE SET calendar_url = EXCLUDED.calendar_url,
                updated_by = EXCLUDED.updated_by, updated_at = now()""".update.run()
      }.unit
    }

  def messagePhoto: Task[Option[Array[Byte]]] =
    db.connect("message-photo")(sql"SELECT message_photo FROM settings WHERE id = 1".query[Option[Array[Byte]]].run().headOption.flatten)

object TrmnlStore:
  private given lineups: DbCodec[Lineup] = Pg.jsonb

  /** A [[Device]], in its fields' order. */
  private val Columns = SqlLiteral(
    "mac, api_key, friendly_id, model, firmware, claimed_by, last_seen_at, battery_volts, wifi_rssi, showing, battery_percent, charging, width, height"
  )

  private val random = SecureRandom()
  // No 0/O or 1/I, so a code read off the screen types back right.
  private val Letters = "ABCDEFGHJKLMNPQRSTUVWXYZ23456789"

  def code(n: Int): String = (1 to n).map(_ => Letters.charAt(random.nextInt(Letters.length))).mkString
