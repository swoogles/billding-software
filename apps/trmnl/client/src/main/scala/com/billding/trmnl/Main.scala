package com.billding.trmnl

import com.billding.platform.client.*
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}

/** TRMNL's page: the displays, every screen as the display draws it (with "Show now"), a quick
  * message, and the rotation (which screens, when, and how often the display wakes).
  */
object Main:
  private val state   = Var(Option.empty[Either[String, State]])
  private val notice  = Notice()
  private val bust    = Var(0) // bumps the previews' links after a change, so they're drawn again
  private val code    = Var("")
  private val message = Var("")
  private val photo   = Var(Option.empty[String]) // a data URL, already made small on the phone
  private val sending = Var(false)
  private val calUrl  = Var("")
  private val linking = Var(false)

  private val Days = List(1 -> "M", 2 -> "T", 3 -> "W", 4 -> "T", 5 -> "F", 6 -> "S", 7 -> "S")

  def main(args: Array[String]): Unit =
    Pwa.Offline.register()
    load()
    Page.render(Page("TRMNL")(
      notice.view,
      child <-- state.signal.map {
        case None           => Text.muted("Loading…")
        case Some(Left(e))  => Text.error(e)
        case Some(Right(s)) => view(s)
      },
    ))

  private def load(): Unit = Http.get[State]("/api/state").foreach(state.set.compose(Some(_)))

  private def changed(result: Either[String, Lineup]): Unit =
    notice.report(result)
    result.foreach(c => state.update(_.map(_.map(_.copy(config = c)))))
    bust.update(_ + 1)

  private def save(c: Lineup): Unit = Http.put[Lineup]("/api/config", c.toJson).foreach(changed)

  private def view(s: State): HtmlElement =
    div(
      pinned(s.config),
      devices(s),
      Section("Screens")(
        Text.hint("Each one as the display will draw it. The display only looks for a new picture when it wakes, so “Show now” lands on its next wake."),
        div(cls := "screens", Screen.values.toList.map(screenCard)),
      ),
      messageSection(s.config),
      calendarSection(s),
      rotation(s),
    )

  // ---- What's pinned ----------------------------------------------------------------------

  private def pinned(c: Lineup): Modifier[HtmlElement] =
    c.pin.flatMap(pin => Screen.find(pin.screen).map(pin -> _)).map { (pin, screen) =>
      Card(cls := "pinned",
        p(strong(s"Showing ${screen.title}"),
          span(" " + (if pin.once then "on the next wake only" else pin.until.fold("until you change it")(u => s"until ${time(u)}")))),
        Actions(Button("Back to the rotation", onClick --> (_ => Http.delete[Lineup]("/api/show").foreach(changed)))),
      )
    }.getOrElse(emptyNode)

  private def time(iso: String): String =
    val d = new scala.scalajs.js.Date(iso)
    val h = d.getHours().toInt
    f"${if h % 12 == 0 then 12 else h % 12}:${d.getMinutes().toInt}%02d ${if h < 12 then "AM" else "PM"}"

  // ---- Displays ---------------------------------------------------------------------------

  private def devices(s: State): HtmlElement =
    val host = s.publicUrl.stripPrefix("https://").stripPrefix("http://")
    Section("Displays")(
      if s.devices.isEmpty then
        div(
          Text.muted("No display has checked in yet."),
          Text.hint(s"When you set up the TRMNL's Wi-Fi, choose a custom server and enter ${s.publicUrl}. It will show a code to claim it with here."),
        )
      else ul(cls := "devices", s.devices.map(d =>
        li(
          div(
            strong(if d.claimed then s"TRMNL ${d.friendlyId}" else s"New display · code ${d.friendlyId}"),
            Text.muted(List(
              d.lastSeen.map(t => s"last woke ${new scala.scalajs.js.Date(t).toLocaleString()}"),
              d.showing.flatMap(Screen.find).map(sc => s"showing ${sc.title}"),
              battery(d),
              d.wifiRssi.map(r => s"Wi-Fi ${signal(r)}"),
              d.width.zip(d.height).filter(_ != (800, 480)).map((w, h) => s"$w×$h"),
              Option(d.firmware).filter(_.nonEmpty).map(f => s"firmware $f"),
            ).flatten.mkString(" · ")),
            s.latestFirmware.filter(l => d.claimed && Firmware.behind(d.firmware, l)).map(l =>
              Text.hint(span(s"Firmware $l is out. ", a(href := s"https://github.com/usetrmnl/trmnl-firmware/releases/tag/v$l",
                target := "_blank", rel := "noopener", "What's new")))
            ).getOrElse(emptyNode),
          ),
          if d.claimed then Button.quiet("Forget", onClick --> (_ =>
            Dialog.confirm(s"Forget TRMNL ${d.friendlyId}?", yes = "Forget", danger = true,
              message = "It will show a new code to claim on its next wake.")(
              Http.delete[State](s"/api/devices/${d.friendlyId}").foreach(r => { notice.report(r); r.foreach(st => state.set(Some(Right(st)))) }))))
          else Button.primary("Claim", onClick --> (_ => claim(d.friendlyId))),
        )
      )),
      form(cls := "row",
        onSubmit.preventDefault --> (_ => claim(code.now())),
        input(typ := "text", placeholder := "Code on the display", maxLength := 6, autoCapitalize := "characters",
          controlled(value <-- code, onInput.mapToValue.map(_.toUpperCase) --> code)),
        button(typ := "submit", cls := "button", "Claim"),
      ),
      Text.hint(s"The display's server: $host"),
    )

  private def battery(d: DeviceView): Option[String] =
    val level = d.batteryPercent.map(p => s"battery about $p%").orElse(d.batteryVolts.map(v => f"battery $v%.2f V"))
    if d.charging.contains(true) then Some(level.fold("charging")(l => s"$l, charging")) else level

  private def signal(rssi: Int): String =
    val word = if rssi >= -60 then "strong" else if rssi >= -70 then "good" else if rssi >= -80 then "weak" else "very weak"
    s"$word ($rssi dBm)"

  private def claim(c: String): Unit =
    if c.trim.nonEmpty then
      Http.post[State](s"/api/devices/${c.trim}/claim", "").foreach { r =>
        notice.report(r)
        r.foreach { st => state.set(Some(Right(st))); code.set(""); notice.ok("Claimed. It shows your screens from its next wake.") }
      }

  // ---- Screens ----------------------------------------------------------------------------

  private def screenCard(screen: Screen): HtmlElement =
    val mode = Var("once")
    Card(cls := "screen",
      img(cls := "preview", alt := s"${screen.title} as the display draws it", widthAttr := 800, heightAttr := 480,
        src <-- bust.signal.map(n => s"/api/preview/${screen.id}.png?v=$n")),
      h3(screen.title),
      Text.muted(screen.blurb),
      div(cls := "row",
        select(
          controlled(value <-- mode, onChange.mapToValue --> mode),
          option(value := "once", "Next wake"),
          option(value := "hour", "For an hour"),
          option(value := "pin", "Until I change it"),
        ),
        Button.primary("Show now", onClick --> (_ =>
          Http.post[Lineup]("/api/show", ShowNow(screen.id, mode.now()).toJson).foreach(changed))),
      ),
    )

  // ---- Calendar ---------------------------------------------------------------------------

  private def setState(r: Either[String, State]): Unit =
    notice.report(r)
    r.foreach(st => state.set(Some(Right(st))))
    bust.update(_ + 1)

  private def calendarSection(s: State): HtmlElement =
    Section("Calendar")(
      s.calendar match
        case Some(where) =>
          Card(
            p(strong("Connected"), span(s" · $where")),
            Text.muted("The family glance shows the week ahead down its left side."),
            Actions(Button.quiet("Disconnect", onClick --> (_ =>
              Dialog.confirm("Disconnect the calendar?", yes = "Disconnect", danger = true,
                message = "The glance goes back to its four squares.")(
                Http.delete[State]("/api/calendar").foreach(setState))))),
          )
        case None =>
          div(
            form(cls := "row",
              onSubmit.preventDefault --> (_ => connectCalendar()),
              input(typ := "url", placeholder := "Secret address in iCal format", autoComplete := "off",
                controlled(value <-- calUrl, onInput.mapToValue --> calUrl)),
              button(typ := "submit", cls := "button primary", disabled <-- linking.signal, "Connect"),
            ),
            Text.hint("In Google Calendar on a computer: Settings → your calendar → Integrate calendar → copy “Secret address in iCal format”. It's private, so it stays on the server and is never shown again."),
          )
    )

  private def connectCalendar(): Unit =
    if calUrl.now().trim.nonEmpty then
      linking.set(true)
      Http.put[State]("/api/calendar", CalendarLink(calUrl.now()).toJson).foreach { r =>
        linking.set(false)
        setState(r)
        r.foreach { _ => calUrl.set(""); notice.ok("Connected. The glance shows it from the display's next wake.") }
      }

  // ---- Quick message ----------------------------------------------------------------------

  private def messageSection(c: Lineup): HtmlElement =
    Section("Quick message")(
      c.message.map(m =>
        Card(
          p(if m.text.nonEmpty then s"“${m.text}”" else "A photo", if m.photo && m.text.nonEmpty then " with a photo" else ""),
          Text.muted(s"from ${m.by.takeWhile(_ != '@')}"),
          Actions(Button("Clear it", onClick --> (_ => Http.delete[Lineup]("/api/message").foreach(changed)))),
        )
      ).getOrElse(emptyNode),
      form(
        onSubmit.preventDefault --> (_ => sendMessage()),
        textArea(rows := 3, placeholder := "A note for the display", maxLength := Lineup.MaxMessage,
          controlled(value <-- message, onInput.mapToValue --> message)),
        div(cls := "row",
          label(cls := "button",
            child.text <-- photo.signal.map(p => if p.isDefined then "Change photo" else "Add a photo"),
            input(typ := "file", accept := "image/*", display := "none",
              onChange.mapToFiles --> (files => files.headOption.foreach(f => shrink(f).foreach(d => photo.set(Some(d)))))),
          ),
          child.maybe <-- photo.signal.map(_.map(_ => Button.quiet("Remove photo", onClick --> (_ => photo.set(None))))),
          button(typ := "submit", cls := "button primary", disabled <-- sending.signal, "Send to the display"),
        ),
        Text.hint("It stays up until you clear it or pick another screen."),
      ),
    )

  private def sendMessage(): Unit =
    sending.set(true)
    Http.post[Lineup]("/api/message", NewMessage(message.now(), photo.now().getOrElse("")).toJson).foreach { r =>
      sending.set(false)
      changed(r)
      r.foreach { _ => message.set(""); photo.set(None); notice.ok("Sent. It shows on the display's next wake.") }
    }

  /** The photo made small on the phone (at most 1600 px, JPEG) before it's sent. */
  private def shrink(file: dom.File): Future[String] =
    val done = Promise[String]()
    val reader = new dom.FileReader()
    reader.onload = _ =>
      val image = dom.document.createElement("img").asInstanceOf[dom.HTMLImageElement]
      image.onload = _ =>
        val scale = math.min(1.0, 1600.0 / math.max(image.naturalWidth, image.naturalHeight))
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.HTMLCanvasElement]
        canvas.width = (image.naturalWidth * scale).toInt
        canvas.height = (image.naturalHeight * scale).toInt
        canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D].drawImage(image, 0, 0, canvas.width.toDouble, canvas.height.toDouble)
        done.success(canvas.toDataURL("image/jpeg", 0.85))
      image.addEventListener("error", (_: dom.Event) => { notice.fail("That photo couldn't be opened."); done.failure(RuntimeException("bad photo")) })
      image.src = reader.result.asInstanceOf[String]
    reader.readAsDataURL(file)
    done.future

  // ---- Rotation ---------------------------------------------------------------------------

  private def rotation(s: State): HtmlElement =
    val c = s.config
    def update(i: Int)(f: Slot => Slot): Unit = save(c.copy(playlist = c.playlist.updated(i, f(c.playlist(i)))))
    def move(i: Int, by: Int): Unit =
      val j = i + by
      if j >= 0 && j < c.playlist.size then
        save(c.copy(playlist = c.playlist.updated(i, c.playlist(j)).updated(j, c.playlist(i))))
    val missing = Screen.values.toList.filterNot(sc => c.playlist.exists(_.screen == sc.id))
    val hours = (0 to 24).toList
    def hourName(h: Int) = if h == 0 || h == 24 then "midnight" else if h == 12 then "noon" else if h < 12 then s"$h AM" else s"${h - 12} PM"

    Section("Rotation")(
      Text.hint("The display takes the next screen allowed at that hour on each wake. With none allowed, it shows the family glance."),
      ul(cls := "slots", c.playlist.zipWithIndex.map { (slot, i) =>
        val screen = Screen.find(slot.screen).get
        li(cls := "slot",
          div(cls := "slot-head",
            Toggle(screen.title, Val(slot.on), on => update(i)(_.copy(on = on))),
            span(cls := "order",
              Button.quiet("↑", aria.label := s"Move ${screen.title} up", disabled := i == 0, onClick --> (_ => move(i, -1))),
              Button.quiet("↓", aria.label := s"Move ${screen.title} down", disabled := i == c.playlist.size - 1, onClick --> (_ => move(i, 1))),
            ),
          ),
          div(cls := "row hours",
            span("From"),
            select(value := slot.from.toString, onChange.mapToValue.map(_.toInt) --> (h => update(i)(_.copy(from = h))),
              hours.init.map(h => option(value := h.toString, selected := h == slot.from, hourName(h)))),
            span("to"),
            select(value := slot.until.toString, onChange.mapToValue.map(_.toInt) --> (h => update(i)(_.copy(until = h))),
              hours.tail.map(h => option(value := h.toString, selected := h == slot.until, hourName(h)))),
          ),
          div(cls := "days", Days.map((d, name) =>
            button(typ := "button", cls := (if slot.days(d) then "day on" else "day"), aria.pressed := slot.days(d).toString, name,
              onClick --> (_ => update(i)(sl => sl.copy(days = if sl.days(d) then sl.days - d else sl.days + d)))))),
        )
      }),
      missing.map(sc => Button(s"Add ${sc.title}", onClick --> (_ => save(c.copy(playlist = c.playlist :+ Slot(sc.id)))))),
      Field("Wake every",
        select(onChange.mapToValue.map(_.toInt) --> (m => save(c.copy(refreshMinutes = m))),
          Lineup.RefreshChoices.map(m => option(value := m.toString, selected := m == c.refreshMinutes, if m < 60 then s"$m minutes" else s"${m / 60} hour${if m > 60 then "s" else ""}"))),
        "More often is fresher; less often makes the battery last longer.",
      ),
      Field("Button double-press",
        select(onChange.mapToValue --> (b => save(c.copy(button = b))),
          Lineup.ButtonChoices.map((id, name) => option(value := id, selected := id == c.button, name))),
        "A single press always shows the next screen. Takes effect after the display's next wake.",
      ),
      Field("Bus from", stopPicker(s.busStops, c.busFrom, v => save(c.copy(busFrom = v)))),
      Field("Bus to", stopPicker(s.busStops, c.busTo, v => save(c.copy(busTo = v)))),
      Field("And to", stopPicker(s.busStops, c.busAlsoTo, v => save(c.copy(busAlsoTo = v)), none = Some("Nowhere else")),
        "The other way from the same stop, so both show side by side."),
    )

  private def stopPicker(stops: List[String], current: String, set: String => Unit, none: Option[String] = None): HtmlElement =
    select(onChange.mapToValue --> set,
      none.toList.map(n => option(value := "", selected := current.isEmpty, n)) ++
        (if stops.contains(current) || current.isEmpty then Nil else List(option(value := current, selected := true, current))) ++
        stops.map(st => option(value := st, selected := st == current, st)))
