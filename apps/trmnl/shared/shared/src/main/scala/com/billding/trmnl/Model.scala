package com.billding.trmnl

import zio.json.*

/** One of the things the display can show. `id` is stable (saved in the playlist). */
enum Screen(val id: String, val title: String, val blurb: String):
  case Glance    extends Screen("glance", "Family glance", "Lunch, the next bus, dance and groceries, on one screen")
  case Groceries extends Screen("groceries", "Groceries", "What's still to buy, from the List app")
  case Bus       extends Screen("bus", "Next bus", "The next few buses from your stop, each way")
  case Fun       extends Screen("fun", "Fun", "A saying from Sayings or a recipe from Feasts, taking turns")
  case Message   extends Screen("message", "Message", "Your quick message or photo")

object Screen:
  def find(id: String): Option[Screen] = values.find(_.id == id)

/** A screen's place in the rotation: on or off, and the hours (Mountain time, 0-24) and days
  * (1 = Monday … 7 = Sunday) it may show. `from` < `until`; a screen with no hours left today waits.
  */
final case class Slot(screen: String, on: Boolean = true, from: Int = 0, until: Int = 24, days: Set[Int] = Slot.EveryDay) derives JsonCodec:
  def allows(hour: Int, day: Int): Boolean = on && days(day) && hour >= from && hour < until

object Slot:
  val EveryDay: Set[Int] = (1 to 7).toSet

/** "Show this now": the screen to show instead of the rotation, until `until` (an ISO instant) or,
  * with none, until it's cleared. `once` is for the next wake only, then it clears itself.
  */
final case class Pin(screen: String, until: Option[String] = None, once: Boolean = false) derives JsonCodec

/** The quick message: text, a photo, or both (the photo itself is stored apart). */
final case class Message(text: String = "", photo: Boolean = false, by: String = "", at: String = "") derives JsonCodec

/** Everything the household has set. One for the whole family (there's one display). */
final case class Lineup(
  playlist: List[Slot] = Lineup.DefaultPlaylist,
  refreshMinutes: Int = 15,
  busFrom: String = "Riverbend (Flag Stop)",
  busTo: String = "Eleventh & Virginia",
  /** A second destination from the same stop, usually the other direction; empty for none. */
  busAlsoTo: String = "4-way (To Mountain)",
  pin: Option[Pin] = None,
  message: Option[Message] = None,
  button: String = Lineup.DefaultButton,
) derives JsonCodec

object Lineup:
  val DefaultPlaylist: List[Slot] = List(
    Slot(Screen.Glance.id),
    Slot(Screen.Bus.id, from = 6, until = 10),
    Slot(Screen.Groceries.id),
    Slot(Screen.Fun.id),
  )
  val RefreshChoices: List[Int] = List(5, 10, 15, 30, 60, 120)

  /** What a double-press of the display's button does (the firmware's `special_function` names).
    * A single press always wakes it for the next screen. Only the ones the server carries out are
    * offered: the firmware does others itself (Wi-Fi setup, sleep) or needs TRMNL's cloud.
    */
  val ButtonChoices: List[(String, String)] = List(
    "rewind"           -> "Go back a screen",
    "toggle_hold"      -> "Hold this screen (again to let go)",
    "restart_playlist" -> "Start the rotation over",
    "none"             -> "Nothing",
  )
  val DefaultButton = "rewind"
  val MaxMessage = 280

  /** Tidies what came in, or says what's wrong with it (shown to the person). */
  def check(in: Lineup): Either[String, Lineup] =
    val slots = in.playlist.filter(s => Screen.find(s.screen).isDefined).distinctBy(_.screen)
    if !RefreshChoices.contains(in.refreshMinutes) then Left("Pick one of the offered refresh times.")
    else if slots.exists(s => s.from < 0 || s.until > 24 || s.from >= s.until) then Left("Each screen's hours must start before they end, between 0 and 24.")
    else if slots.exists(s => s.days.isEmpty || !s.days.subsetOf(Slot.EveryDay)) then Left("Each screen needs at least one day.")
    else if in.busFrom.trim.isEmpty || in.busTo.trim.isEmpty then Left("Pick both bus stops.")
    else if !ButtonChoices.exists(_._1 == in.button) then Left("Pick one of the offered button actions.")
    else Right(in.copy(playlist = slots, busFrom = in.busFrom.trim, busTo = in.busTo.trim, busAlsoTo = in.busAlsoTo.trim))

/** A display, as the page shows it. `claimed` is false until someone in the family takes it. */
final case class DeviceView(
  friendlyId: String,
  model: String,
  firmware: String,
  claimed: Boolean,
  lastSeen: Option[String],
  batteryVolts: Option[Double],
  wifiRssi: Option[Int],
  showing: Option[String],
  batteryPercent: Option[Int] = None,
  charging: Option[Boolean] = None,
  width: Option[Int] = None,
  height: Option[Int] = None,
) derives JsonCodec

/** What the page loads: the settings, the displays, and the choices it offers. `calendar` says
  * whether a calendar is connected (a short hint, never the private address itself).
  */
final case class State(
  config: Lineup,
  devices: List[DeviceView],
  busStops: List[String],
  publicUrl: String,
  calendar: Option[String] = None,
  latestFirmware: Option[String] = None,
) derives JsonCodec

object Firmware:
  /** Whether `have` ("1.8.16" or "v1.8.16") is an older release than `latest`. */
  def behind(have: String, latest: String): Boolean =
    def parts(v: String) = v.trim.stripPrefix("v").split("[.-]").toList.map(_.toIntOption.getOrElse(0))
    val (a, b) = (parts(have), parts(latest))
    val n = math.max(a.size, b.size)
    val cmp = a.padTo(n, 0).zip(b.padTo(n, 0)).map((x, y) => x.compare(y)).find(_ != 0).getOrElse(0)
    have.trim.nonEmpty && cmp < 0

/** A calendar's private iCal address, pasted on the page. */
final case class CalendarLink(url: String) derives JsonCodec

/** "Show this now" from the page: `mode` is "once", "hour" or "pin". */
final case class ShowNow(screen: String, mode: String) derives JsonCodec

/** A new quick message. `photo` is a data URL (JPEG or PNG), or empty for text alone. */
final case class NewMessage(text: String, photo: String = "") derives JsonCodec
