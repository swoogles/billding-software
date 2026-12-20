package com.billding.dance

import com.billding.platform.client.{Button, History, Http, Nearest, Sheet, Strip, Text, Toast, Trackpad}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.util.Try

/** A piece's leaders make its formations on a phone, one per section of the song. The sections run
  * along the top; tap dancers on the stage to pick them, then slide a finger on the trackpad below
  * to move them (nobody drags small dots). An empty section starts as a copy of a neighbour. Each
  * change saves that section by itself a moment later.
  */
object FormationEditor:
  /** How the trackpad feels, kept on this phone. `speed`: stage squares a slide across the pad moves, halved.
    * Two fingers turn or pinch around the picked group's middle, or the stage's (`aroundStage`);
    * `turnSnap` turns in 15° steps, and `snapTwist` lands turned or pinched dancers on half squares.
    */
  final case class Settings(speed: Int = 4, boost: Boolean = true, snapLive: Boolean = true, ghost: Boolean = true,
      buzz: Boolean = true, sound: Boolean = true, aroundStage: Boolean = false, turnSnap: Boolean = false,
      snapTwist: Boolean = true, songTimes: Boolean = false) derives JsonCodec:
    def feel: Trackpad.Feel = Trackpad.Feel(unitsPerWidth = speed * 2.0, boost = boost, step = 0.5, snapWhileSliding = snapLive, buzz = buzz,
      turnStep = if turnSnap then math.toRadians(15) else 0)

  private val SettingsKey = "dance.trackpad"
  private def loadSettings = Try(Option(dom.window.localStorage.getItem(SettingsKey))).toOption.flatten
    .flatMap(_.fromJson[Settings].toOption).getOrElse(Settings())

  private type Spots = Map[String, (Double, Double)]
  private def spotsOf(s: SectionSpots): Spots = s.spots.map((d, _) => d -> s.spot(d))
  private def time(t: Double) = f"${(t / 60).toInt}%d:${(t % 60).toInt}%02d"
  /** To the tenth of a second, for lining a formation up with a video's clock. */
  private def fineTime(t: Double) = { val d = math.round(t * 10); f"${d / 600}%d:${(d % 600) / 10}%02d.${d % 10}%d" }

  /** The song, where the page has one: the editor pauses it on opening, and plays a section while previewing. */
  final case class Sound(pause: () => Unit, playFrom: Double => Unit, now: () => Option[Double])

  /** Opens the editor over the whole page; `closed` runs when the leader is done. `at`: seconds into
    * the song that a video or the music was showing, to open on the formation up then.
    */
  def open(piece: String, closed: () => Unit, sound: Option[Sound] = None, at: Option[Double] = None): Unit =
    if dom.document.querySelector(".editor") == null then
      sound.foreach(_.pause())
      show(piece, closed, sound, at)

  private def show(piece: String, closed: () => Unit, sound: Option[Sound], at: Option[Double]): Unit =
    val host = dom.document.createElement("div")
    dom.document.body.appendChild(host)
    dom.document.body.classList.add("editing-formations")
    var flush: () => Unit = () => ()
    lazy val root: RootNode = render(host, view(piece, sound, at, f => flush = f, () => {
      flush()
      root.unmount(); host.parentNode.removeChild(host)
      dom.document.body.classList.remove("editing-formations")
      closed()
    }))
    root: Unit

  private def view(piece: String, sound: Option[Sound], at: Option[Double], onFlush: (() => Unit) => Unit, close: () => Unit): HtmlElement =
    val name  = Butte.piece(piece).map(_.name).getOrElse(piece)
    val state = Var(Option.empty[Either[String, (StageSheet, MusicSheet)]])
    val again = Var(false)                    // the leaders asked to set the piece up from scratch
    var flushNow: () => Unit = () => ()
    def load(): Unit =
      Http.get[StageSheet](s"/api/stage/$piece").zip(Http.get[MusicSheet](s"/api/music/$piece")).foreach { (a, b) =>
        state.set(Some(for s <- a; m <- b yield (s, m)))
      }
    load()
    div(cls := "editor", role := "dialog", aria.label := s"Formations for $name",
      child <-- state.signal.combineWith(again.signal).map {
        case (None, _)          => frame(name, "", close)(Text.muted("Loading…"))
        case (Some(Left(e)), _) => frame(name, "", close)(Text.error(e))
        case (Some(Right((sheet, music))), redo) =>
          val cues = music.sheet.cues.sortBy(_.at)
          if cues.isEmpty then frame(name, "", close)(div(cls := "editor-start",
            Text.note("Mark this song's sections first (Practice → Music → the song's cues). Each section then gets a formation.")))
          // Every section empty is the same as never started: set the dancers up again.
          else sheet.blocking.filter(b => b.sections.nonEmpty && !redo) match
            case None => starting(piece, name, sheet, music, close, sheet.blocking,
              Option.when(redo)(() => { state.set(None); again.set(false); load() }),
              s => { state.set(Some(Right((s, music)))); again.set(false) })
            case Some(b) => editing(piece, name, b, music.sheet, sound, at, f => { flushNow = f; onFlush(f) }, close,
              () => { flushNow(); again.set(true) })
      },
    )

  private def frame(name: String, detail: String, close: () => Unit)(content: Modifier[HtmlElement]*): HtmlElement =
    div(cls := "editor-frame",
      div(cls := "editor-head",
        div(span(cls := "editor-title", name), span(cls := "editor-detail", detail)),
        Button.primary(cls := "small", "Done", onClick --> (_ => close()))),
      content)

  /** No formations yet, or starting the piece over: from an uploaded file, or from groups of dancers.
    * `previous` fills in the groups the piece had; `back` (when starting over) keeps its formations.
    */
  private def starting(piece: String, name: String, sheet: StageSheet, music: MusicSheet, close: () => Unit,
      previous: Option[Blocking], back: Option[() => Unit], started: StageSheet => Unit): HtmlElement =
    val problem = Var(Option.empty[String])
    val groups  = Var(previous.filter(_.teams.nonEmpty)
      .fold(List("A" -> "12"))(b => Groups.order(b.teams).map(t => t -> b.teams(t).size.toString)))
    def save(b: Blocking): Unit = Http.put[StageSheet](s"/api/stage/$piece/blocking", b.toJson).foreach {
      case Right(s) => started(s)
      case Left(e)  => problem.set(Some(e))
    }
    def set(i: Int, f: ((String, String)) => (String, String)): Unit = groups.update(g => g.lift(i).fold(g)(r => g.updated(i, f(r))))
    val stage = previous.map(_.stage).orElse(sheet.plan.map(_.stage)).getOrElse(StageSize(7, 5, 2))
    def go(): Unit =
      val g     = groups.now().map((n, c) => (n.trim, c.trim.toIntOption))
      val total = g.flatMap(_._2).sum
      if g.exists(_._1.isEmpty) then problem.set(Some("Give every group a name."))
      else if g.map(_._1.toLowerCase).distinct.size != g.size then problem.set(Some("Give each group a different name."))
      else if g.exists(_._2.forall(_ < 1)) then problem.set(Some("Every group needs at least one dancer."))
      else if total > Blocking.MaxDancers then problem.set(Some(s"Up to ${Blocking.MaxDancers} dancers in all."))
      else
        val fresh = Blocking.start(stage, g.map((n, c) => n -> c.getOrElse(0)), music.sheet.cues.sortBy(_.at).headOption)
        save(fresh.copy(names = Blocking.tidyNames(fresh, previous.fold(Map.empty[String, String])(_.names))))
    frame(name, "", close)(div(cls := "editor-start",
      p(if back.isDefined then "Start this piece over: say who's in it, and the first section puts everyone in rows."
        else "Each section of the song gets a formation. Pick dancers on the stage, then slide on the pad under it to move them."),
      Option.when(back.isEmpty)(sheet.plan.map(plan => div(
        Button.primary("Start from the uploaded formations", onClick --> (_ => save(Blocking.from(plan, music.sheet)))),
        Text.hint("Every section starts where the uploaded file has everyone at that moment.")))).flatten,
      div(cls := "editor-groups",
        span(cls := "editor-groups-head", span("Group"), span("Dancers")),
        children <-- groups.signal.map(_.indices.toList).split(identity) { (i, _, _) =>
          val row = groups.signal.map(_.lift(i).getOrElse("" -> ""))
          div(cls := "editor-group",
            span(cls := "editor-group-swatch", aria.hidden := true, styleAttr := s"background:${StageMap.colour(i)}"),
            input(typ := "text", maxLength := Groups.MaxName, aria.label := s"Group ${i + 1} name",
              value <-- row.map(_._1), onInput.mapToValue --> (v => set(i, (_, c) => (v, c)))),
            input(typ := "number", minAttr := "1", maxAttr := Blocking.MaxDancers.toString, inputMode := "numeric",
              aria.label <-- row.map(r => s"Dancers in ${if r._1.trim.isEmpty then s"group ${i + 1}" else r._1}"),
              value <-- row.map(_._2), onInput.mapToValue --> (v => set(i, (n, _) => (n, v)))),
            button(typ := "button", cls := "editor-group-remove", aria.label := s"Remove group ${i + 1}", "✕",
              disabled <-- groups.signal.map(_.size <= 1), onClick --> (_ => groups.update(_.patch(i, Nil, 1)))))
        },
        child.maybe <-- groups.signal.map(g => Option.when(g.size < Groups.Max)(
          Button.quiet("+ Add a group", onClick --> (_ => groups.update(g => g :+ (Groups.nextName(g.map(_._1)) -> "6")))))),
        Text.hint(child.text <-- groups.signal.map { g =>
          val total = g.flatMap(_._2.trim.toIntOption).sum
          s"$total dancer${if total == 1 then "" else "s"} · numbered 1 to $total, group by group · up to ${Groups.Max} groups"
        })),
      Option.when(back.isDefined)(Text.note("Starting replaces every formation in this piece.")),
      if back.isDefined then Button.danger("Start over with these dancers", onClick --> (_ => go()))
      else Button(if sheet.plan.isEmpty then "Start" else "Start fresh instead", onClick --> (_ => go())),
      back.map(b => Button.quiet("Keep the current formations", onClick --> (_ => b()))),
      child.maybe <-- problem.signal.map(_.map(Text.error(_))),
    ))

  private def editing(piece: String, name: String, start: Blocking, sheet: CueSheet, sound: Option[Sound], at: Option[Double],
      onFlush: (() => Unit) => Unit,
      close: () => Unit, startOver: () => Unit): HtmlElement =
    val S        = svg
    val cues     = sheet.cues.sortBy(_.at).toVector
    val stage    = start.stage
    val dancers  = start.dancers
    val colourOf = StageMap.colours(start.teams)
    val labelOf  = start.teams.toList.flatMap((t, ns) => ns.sorted.zipWithIndex.map((n, i) => n.toString -> s"$t${i + 1}")).toMap
    val names    = Var(start.names)            // what the leaders call each dancer, by number
    val naming   = Var(false)                 // the sheet for naming them
    /** A dancer's name, or their group and place ("X4") until they have one. */
    def nameOf(n: String): String = names.now().get(n).map(_.trim).filter(_.nonEmpty).getOrElse(labelOf(n))
    val blocking = Var(start)
    // Where the video or song was when the leader tapped Edit, else the first section with a formation.
    val opening  = at.flatMap(start.whereAt(sheet, _))
    val cur      = Var(opening.fold(cues.indexWhere(c => start.sections.contains(c.id)).max(0))(_._1))
    val picked   = Var(List.empty[String])
    val shown    = Var(Option.empty[Spots])   // mid-slide or mid-preview
    val from     = Var(Option.empty[Spots])   // where the picked dancers were when the finger landed
    val pivot    = Var(Option.empty[(Double, Double)])   // what two fingers turn around, while they do
    val part     = Var(opening.fold(0)(_._2))  // which of the section's formations: 0 its own, then b, c…
    val settings = Var(loadSettings)
    val open     = Var(false)                 // the settings sheet
    val starting = Var(false)                 // the sheet for starting a formation over
    val history  = History[(String, Option[SectionSpots])]()
    val toast    = Toast()
    val status   = Var("")
    var frame    = 0
    val playing  = Var(false)                 // a preview is running
    var resume   = 0                          // the formation to come back to when it ends

    def cue = cues(cur.now())
    def sectionAt(i: Int) = blocking.now().sections.get(cues(i).id)
    def filledBefore(i: Int) = (i - 1 to 0 by -1).find(sectionAt(_).nonEmpty)
    def filledAfter(i: Int)  = (i + 1 until cues.size).find(sectionAt(_).nonEmpty)
    val section: Signal[Option[SectionSpots]] = blocking.signal.combineWith(cur.signal).map((b, i) => b.sections.get(cues(i).id))
    /** The formation being edited, on its own. */
    val current: Signal[Option[SectionSpots]] = section.combineWith(part.signal).map((s, p) => s.map(_.part(p)))
    def partNow: Option[SectionSpots] = sectionAt(cur.now()).map(_.part(part.now()))
    def letter(i: Int) = ('a' + i).toChar.toString
    /** How many counts the section lasts, up to the next one. */
    def roomIn(i: Int): Int = cues.lift(i + 1).fold(128)(n => math.max(1, math.floor((n.at - cues(i).at) / sheet.beat - 0.01).toInt))
    /** The formation just before this one: the section's previous one, or where the last filled section ends. */
    def before(i: Int, p: Int): Option[SectionSpots] =
      if p > 0 then sectionAt(i).map(_.part(p - 1)) else filledBefore(i).flatMap(sectionAt).map(_.last)

    /** The formation just after this one: the section's next one, or where the next filled section starts. */
    def after(i: Int, p: Int): Option[SectionSpots] =
      sectionAt(i).flatMap(_.parts.lift(p + 1)).map(x => SectionSpots(x.spots, x.counts))
        .orElse(filledAfter(i).flatMap(sectionAt).map(_.part(0)))

    // Saving: each section a moment after its last change, by itself.
    val timers   = scala.collection.mutable.Map.empty[String, Int]
    var inFlight = 0
    def send(id: String): Unit =
      timers.remove(id)
      inFlight += 1; status.set("Saving…")
      val call = blocking.now().sections.get(id) match
        case Some(s) => Http.put[StageSheet](s"/api/stage/$piece/sections/$id", s.toJson)
        case None    => Http.delete[StageSheet](s"/api/stage/$piece/sections/$id")
      call.foreach { r =>
        inFlight -= 1
        r match
          case Left(e)  => status.set(s"Not saved: $e")
          case Right(_) => if inFlight == 0 && timers.isEmpty then status.set("Saved")
      }
    def later(id: String): Unit =
      timers.get(id).foreach(dom.window.clearTimeout)
      timers(id) = dom.window.setTimeout(() => send(id), 700)
      status.set("Saving…")
    // Names save on their own, a moment after the last keystroke.
    var namesTimer = Option.empty[Int]
    def sendNames(): Unit =
      namesTimer = None
      inFlight += 1; status.set("Saving…")
      Http.put[StageSheet](s"/api/stage/$piece/names", names.now().toJson).foreach { r =>
        inFlight -= 1
        r match
          case Left(e)  => status.set(s"Names not saved: $e")
          case Right(_) => if inFlight == 0 && timers.isEmpty then status.set("Saved")
      }
    def nameLater(): Unit =
      namesTimer.foreach(dom.window.clearTimeout)
      namesTimer = Some(dom.window.setTimeout(() => sendNames(), 700))
      status.set("Saving…")
    onFlush { () =>
      timers.keys.toList.foreach { id => timers.get(id).foreach(dom.window.clearTimeout); send(id) }
      namesTimer.foreach { t => dom.window.clearTimeout(t); sendNames() }
    }

    def change(id: String, f: Option[SectionSpots] => Option[SectionSpots], remember: Boolean = true): Unit =
      val before = blocking.now().sections.get(id)
      val after  = f(before)
      if after != before then
        if remember then history.remember(id -> before)
        blocking.update(b => b.copy(sections = after.fold(b.sections - id)(s => b.sections + (id -> s))))
        later(id)
    def here(f: SectionSpots => SectionSpots): Unit =
      val p = part.now()
      change(cue.id, _.map(s => s.withPart(p, f(s.part(p)))))

    def go(i: Int): Unit = { stop(); cur.set(i); part.set(0); shown.set(None); chooser.close() }
    def goPart(p: Int): Unit = { stop(); part.set(p); shown.set(None); chooser.close() }
    def toggle(n: String): Unit = picked.update(p => if p.contains(n) then p.filterNot(_ == n) else p :+ n)

    // A sub-formation: where it starts in the section, adding one, taking one away.
    // Moving one's start moves the ones after it by as much, so the order stays as it is.
    def startAt(n: Int): Unit =
      val p    = part.now()
      val was  = sectionAt(cur.now()).map(_.parts.map(_.at))
      change(cue.id, _.map(_.shifted(p, n, roomIn(cur.now()))))
      for old <- was; now <- sectionAt(cur.now()).map(_.parts.map(_.at)) do
        val moved = old.indices.count(k => k != p && old(k) != now(k))
        if moved > 0 then toast.show(s"Moved ${letter(p)} and $moved other${if moved == 1 then "" else "s"} with it (Undo puts them back)")
    def addPart(): Unit = sectionAt(cur.now()).foreach { s =>
      val last  = s.parts.last
      val taken = s.parts.map(_.at).toSet
      val room  = roomIn(cur.now())
      ((last.at + last.counts + 4) +: (last.at + 1 until room)).find(n => n < room && !taken(n)) match
        case None => toast.show(s"No room left in ${cue.name} for another formation")
        case Some(n) =>
          change(cue.id, _.map(x => x.copy(subs = (Sub(n, last.spots, 2) :: x.subs).sortBy(_.at))))
          sectionAt(cur.now()).foreach(x => goPart(x.parts.indexWhere(_.at == n)))
          toast.show(s"Added ${letter(part.now())}: a copy of ${letter(part.now() - 1)}")
    }

    lazy val chooser: Nearest.Chooser[String] = Nearest.Chooser[String](n => n,
      n => styleAttr := s"background:${colourOf(n)};color:#111", n => picked.now().contains(n), toggle)

    // A tap on the stage picks the nearest dancer; several under the finger, and it asks which.
    def tapped(e: dom.MouseEvent, svgEl: dom.svg.SVG, wrap: dom.Element): Unit =
      partNow.foreach { s =>
        val m  = svgEl.getScreenCTM().inverse()
        val pt = svgEl.createSVGPoint(); pt.x = e.clientX; pt.y = e.clientY
        val at = pt.matrixTransform(m)
        val fingertip = 22 * m.a
        Nearest.pick(dancers.map(d => (d, s.spot(d)._1, s.spot(d)._2)), at.x, at.y, math.max(0.55, fingertip), 0.6) match
          case Nil      => chooser.close()
          case List(n)  => chooser.close(); toggle(n)
          case several  =>
            val r = wrap.getBoundingClientRect()
            chooser.open(several, math.min(r.width - 60, math.max(60, e.clientX - r.left)), math.max(56, e.clientY - r.top))
      }

    def drag(): Option[Trackpad.Drag] =
      chooser.close() // a finger on the pad means the picking is done
      partNow.flatMap { s =>
        val who = picked.now()
        Option.when(who.nonEmpty) {
          val base = spotsOf(s)
          val us = who.map(base(_)._1); val vs = who.map(base(_)._2)
          from.set(Some(base.filter((d, _) => who.contains(d))))
          new Trackpad.Drag:
            val limits = Trackpad.Limits(-stage.half_width - stage.wing - us.min, stage.half_width + stage.wing - us.max,
              -stage.half_depth - vs.min, stage.half_depth - vs.max)
            def moved(x: Double, y: Double): Unit = shown.set(Some(base ++ who.map(d => d -> (base(d)._1 + x, base(d)._2 + y))))
            def done(x: Double, y: Double): Unit =
              shown.set(None); from.set(None)
              if x != 0 || y != 0 then here(_.moved(who, x, y))
        }
      }

    /** Two fingers on the pad: turn or pinch the picked dancers around their middle (or the stage's), kept on the stage. */
    def twist(): Option[Trackpad.Twisting] =
      chooser.close()
      partNow.flatMap { s =>
        val who = picked.now()
        Option.when(who.nonEmpty) {
          val base   = spotsOf(s)
          val set    = settings.now()
          val centre = if set.aroundStage then (0.0, 0.0) else Trackpad.centre(who.map(base))
          def keep(p: (Double, Double)) = (math.max(-stage.half_width - stage.wing, math.min(stage.half_width + stage.wing, p._1)),
            math.max(-stage.half_depth, math.min(stage.half_depth, p._2)))
          def placed(t: Trackpad.Twist) = who.map(d => d -> keep(t(base(d), centre))).toMap
          from.set(Some(base.filter((d, _) => who.contains(d)))); pivot.set(Some(centre))
          new Trackpad.Twisting:
            def changed(t: Trackpad.Twist): Unit = shown.set(Some(base ++ placed(t)))
            def done(t: Trackpad.Twist): Unit =
              shown.set(None); from.set(None); pivot.set(None)
              if t != Trackpad.Twist.Undecided then
                val half = (v: Double) => if set.snapTwist then math.round(v * 2) / 2.0 else v
                val to   = placed(t).map((d, p) => d -> List(half(p._1), half(p._2)))
                here(x => x.copy(spots = x.spots ++ keep2(to)))
            private def keep2(m: Map[String, List[Double]]) = m.map((d, p) => d -> { val (u, v) = keep((p(0), p(1))); List(u, v) })
        }
      }

    def stop(): Unit =
      dom.window.cancelAnimationFrame(frame)
      if playing.now() then
        playing.set(false); shown.set(None); part.set(resume)
        if settings.now().sound then sound.foreach(_.pause())

    /** The whole section, a → b → c, as dancers will see it, with its music unless muted. */
    def preview(): Unit =
      stop()
      val i = cur.now()
      val b = blocking.now()
      (sectionAt(i), b.plan(sheet)) match
        case (None, _) | (_, None) => toast.show("No formation here yet")
        case (Some(s), Some(plan)) =>
          val from  = cues(i).at
          val parts = s.parts.map(x => from + x.at * sheet.beat)
          val last  = parts.last + s.last.counts * sheet.beat + 0.6
          val end   = cues.lift(i + 1).fold(last)(n => math.min(n.at, last))
          val music = sound.filter(_ => settings.now().sound)
          music.foreach(_.playFrom(from))
          val t0 = dom.window.performance.now()
          // With music, the song's own clock leads, so the dots stay on the beat.
          def clock(): Double = music.flatMap(_.now()).filter(t => t >= from - 1 && t <= end + 1)
            .getOrElse(from + (dom.window.performance.now() - t0) / 1000)
          def tick(): Unit =
            val t = clock()
            shown.set(Some(plan.at(t).spots))
            val p = parts.lastIndexWhere(_ <= t + 0.01).max(0)
            if p != part.now() then part.set(p)
            if t < end then frame = dom.window.requestAnimationFrame(_ => tick()) else stop()
          resume = part.now(); playing.set(true); part.set(0); chooser.close()
          frame = dom.window.requestAnimationFrame(_ => tick())

    def undo(): Unit = history.undo() match
      case None => toast.show("Nothing to undo")
      case Some((id, before)) =>
        change(id, _ => before, remember = false)
        val i = cues.indexWhere(_.id == id).max(0)
        val p = part.now()
        if i != cur.now() then go(i)
        else goPart(sectionAt(i).fold(0)(s => math.min(p, s.parts.size - 1)))

    /** Ways to start the formation being edited over: (title, what it takes, the spots, the toast). */
    val restarts: Signal[List[(String, String, Option[Map[String, List[Double]]], String)]] =
      blocking.signal.combineWith(cur.signal, part.signal, picked.signal).map { (_, i, p, who) =>
        // With dancers picked, the copies move only them; everyone else stays where they are.
        val mine  = sectionAt(i).fold(Map.empty[String, List[Double]])(_.part(p).spots)
        def only(to: Map[String, List[Double]]) = if who.isEmpty then to else mine ++ to.filter((d, _) => who.contains(d))
        val whom  = if who.isEmpty then "" else s" · the ${who.size} picked"
        val prev = if p > 0 then letter(p - 1) else filledBefore(i).fold("")(j => s"where ${cues(j).name} ends")
        val next = if sectionAt(i).exists(_.parts.size > p + 1) then letter(p + 1)
          else filledAfter(i).fold("")(j => s"where ${cues(j).name} starts")
        List(
          ("Copy previous", before(i, p).fold("Nothing before it")(_ => prev + whom),
            before(i, p).map(b => only(b.spots)), s"Copied $prev$whom"),
          ("Spread into grid", "Number order, evenly spaced", Some(Blocking.grid(stage, dancers)), "Spread into a grid"),
          ("Copy next", after(i, p).fold("Nothing after it")(_ => next + whom), after(i, p).map(a => only(a.spots)), s"Copied $next$whom"),
        )
      }

    def restart(to: Map[String, List[Double]], said: String): Unit =
      stop(); chooser.close(); starting.set(false)
      here(_.copy(spots = to))
      toast.show(s"$said (Undo brings it back)")

    def restartButtons(mods: Modifier[HtmlElement]*): HtmlElement =
      div(cls := "editor-restarts", mods,
        children <-- restarts.map(_.map { (title, detail, to, said) =>
          button(typ := "button", cls := "editor-restart", disabled := to.isEmpty,
            div(cls := "editor-restart-picture", to.map(s => mini(SectionSpots(s)))),
            span(cls := "editor-restart-title", title), span(cls := "editor-restart-detail", detail),
            onClick --> (_ => to.foreach(restart(_, said))))
        }))

    /** Holding a finger on a formation's card: open its start-over sheet, without the tap that follows. */
    def held(i: Int): Modifier[HtmlElement] =
      var timer = 0; var fired = false; var x0 = 0.0; var y0 = 0.0
      def cancel(): Unit = dom.window.clearTimeout(timer)
      Seq[Modifier[HtmlElement]](
        onPointerDown --> { e =>
          fired = false; x0 = e.clientX; y0 = e.clientY; cancel()
          timer = dom.window.setTimeout(() => { fired = true; goPart(i); starting.set(true) }, 500)
        },
        onPointerMove --> (e => if math.hypot(e.clientX - x0, e.clientY - y0) > 10 then cancel()),
        onPointerUp --> (_ => cancel()), onPointerCancel --> (_ => cancel()), onPointerLeave --> (_ => cancel()),
        onContextMenu.preventDefault --> (_ => ()),
        onClick.useCapture --> (e => if fired then { fired = false; e.stopPropagation(); e.preventDefault() }),
      )

    /** One chip per group, to pick or unpick a whole group in one tap. None with a single group. */
    def groupChips(empty: Signal[Boolean]): Modifier[HtmlElement] =
      val order = Groups.order(start.teams)
      Option.when(order.size > 1)(div(cls := "editor-pick-groups", cls("invisible") <-- empty, span("Pick"),
        order.zipWithIndex.map { (g, i) =>
          val members = start.teams(g).sorted.map(_.toString)
          val in      = picked.signal.map(p => members.count(p.contains))
          button(typ := "button", cls := "editor-pick-group", cls("on") <-- in.map(_ == members.size),
            aria.label <-- in.map(n => if n == members.size then s"Unpick group $g" else s"Pick group $g"),
            span(cls := "editor-pick-dot", styleAttr := s"background:${StageMap.colour(i)}"), g,
            small(child.text <-- in.map(n => if n == members.size then s"${members.size} ✓" else if n > 0 then s"$n/${members.size}" else s"${members.size}")),
            onClick --> { _ =>
              val p = picked.now()
              picked.set(if members.forall(p.contains) then p.filterNot(members.contains) else p ++ members.filterNot(p.contains))
            })
        })).fold[Modifier[HtmlElement]](emptyMod)(identity)

    def setSettings(f: Settings => Settings): Unit =
      settings.update(f); Try(dom.window.localStorage.setItem(SettingsKey, settings.now().toJson)): Unit

    def mini(s: SectionSpots): SvgElement =
      S.svg(S.viewBox := s"${-stage.half_width - stage.wing} ${-stage.half_depth} ${2 * (stage.half_width + stage.wing)} ${2 * stage.half_depth}",
        S.rect(S.x := s"${-stage.half_width - stage.wing}", S.y := s"${-stage.half_depth}", S.width := s"${2 * (stage.half_width + stage.wing)}",
          S.height := s"${2 * stage.half_depth}", S.cls := "stage-wing"),
        S.rect(S.x := s"${-stage.half_width}", S.y := s"${-stage.half_depth}", S.width := s"${2 * stage.half_width}",
          S.height := s"${2 * stage.half_depth}", S.cls := "stage-floor"),
        dancers.map(d => S.circle(S.cx := s"${s.spot(d)._1}", S.cy := s"${s.spot(d)._2}", S.r := "0.55", StageMap.fill(colourOf(d)))))

    val strip = Strip("Song sections", blocking.signal.map(b => cues.toList.zipWithIndex.map((c, j) => (j, c, b.sections.get(c.id)))),
      (j: Int, _: Cue, _: Option[SectionSpots]) => j, cur.signal) { (j, item) =>
      val c = cues(j)
      Strip.card(c.name, item.map(_._3.fold(0)(_.parts.size)).distinct.map(n => if n > 1 then s"${time(c.at)} · $n" else time(c.at)),
        cur.signal.map(_ == j), item.map(_._3.map(_.part(0))).distinct.map(_.map(mini)), () => go(j))
    }

    // The section's own formations, a, b, c…, under the sections.
    val subStrip = Strip("Formations in this section",
      section.map(_.fold(List.empty[(Int, Sub)])(_.parts.toList.zipWithIndex.map(_.swap))), (i: Int, _: Sub) => i, part.signal) { (i, item) =>
      // Tapping the card being edited again (it wears a ⋯), or holding any card, offers to start it over.
      // Counts by default; song times (to match a video's clock) when the leader asks for them in ⚙.
      val said = item.combineWith(cur.signal, settings.signal.map(_.songTimes)).map { (_, sub, j, times) =>
        if times then fineTime(cues(j).at + sub.at * sheet.beat) else if sub.at == 0 then "start" else s"count ${sub.at}"
      }.distinct
      Strip.card(letter(i), said, part.signal.map(_ == i),
        item.map(x => Some(mini(SectionSpots(x._2.spots)))),
        () => if part.now() == i && !playing.now() then starting.set(true) else goPart(i)
      ).amend(held(i), aria.hasPopup := true,
        child.maybe <-- part.signal.map(_ == i).distinct.map(on => Option.when(on)(
          span(cls := "editor-more", aria.hidden := true, "⋯"))))
    }

    val spots: Signal[Option[Spots]] = shown.signal.combineWith(current).map((sh, s) => sh.orElse(s.map(spotsOf)))
    val ghosts: Signal[List[(Double, Double, Boolean)]] =
      blocking.signal.combineWith(cur.signal, part.signal, settings.signal, from.signal, shown.signal).map { (b, i, p, set, fr, sh) =>
        val prev = if set.ghost && (sh.isEmpty || fr.nonEmpty) && b.sections.contains(cues(i).id) then before(i, p) else None
        prev.toList.flatMap(p => dancers.map(d => (p.spot(d)._1, p.spot(d)._2, false))) ++
          fr.toList.flatMap(_.values.map((u, v) => (u, v, true)))
      }

    val stageWrap = div(cls := "editor-stage")
    val svgEl = S.svg(S.cls := "stage", S.viewBox := StageMap.viewBox(stage), S.role := "img",
      S.svgAttr("aria-label", com.raquo.laminar.codecs.StringAsIsCodec, None) := "The stage, audience at the bottom. Tap dancers to pick them.",
      StageMap.floor(stage),
      S.g(children <-- ghosts.map(_.map((u, v, start) => S.circle(S.cx := s"$u", S.cy := s"$v", S.r := (if start then "0.42" else "0.36"),
        S.cls := "stage-ghost")))),
      dancers.map { n =>
        val isPicked = picked.signal.map(_.contains(n))
        S.g(S.cls := "stage-dancer",
          S.cls("picked") <-- isPicked,
          S.cls("hidden") <-- spots.map(_.isEmpty),
          S.transform <-- spots.map(_.flatMap(_.get(n)).fold("")((u, v) => s"translate($u $v)")),
          S.circle(S.r <-- isPicked.map(if _ then "0.5" else "0.42"), StageMap.fill(colourOf(n))),
          S.text(S.textAnchor := "middle", S.dominantBaseline := "central", S.cls := "stage-number", n))
      },
      // Only one dancer picked: their name over their dot, following it as it moves.
      StageMap.nameTag(stage, picked.signal.combineWith(spots, names.signal).map {
        case (List(n), sp, _) => sp.flatMap(_.get(n)).map((u, v) => (nameOf(n), colourOf(n), u, v))
        case _                => None
      }),
      S.g(S.cls := "stage-pivot", children <-- pivot.signal.map(_.toList.flatMap((u, v) => List(
        S.line(S.x1 := s"${u - 0.35}", S.x2 := s"${u + 0.35}", S.y1 := s"$v", S.y2 := s"$v"),
        S.line(S.x1 := s"$u", S.x2 := s"$u", S.y1 := s"${v - 0.35}", S.y2 := s"${v + 0.35}"),
        S.circle(S.cx := s"$u", S.cy := s"$v", S.r := "0.14"))))),
    )
    stageWrap.amend(svgEl, chooser.view, onClick --> (e => tapped(e, svgEl.ref, stageWrap.ref)))
    // Beside the stage, never on it, so no button hides a dancer: how many are picked and Clear, and Swap when two are.
    val side = div(cls := "editor-side",
      button(typ := "button", cls := "editor-side-button", disabled <-- picked.signal.map(_.isEmpty),
        aria.label <-- picked.signal.map(p => s"Unpick everyone (${p.size} picked)"),
        span(cls := "editor-side-count", child.text <-- picked.signal.map(_.size.toString)),
        span(cls := "editor-side-word", "UNPICK"),
        onClick --> (_ => { picked.set(Nil); chooser.close() })),
      child.maybe <-- picked.signal.map(_.size == 2).distinct.map(two => Option.when(two)(
        button(typ := "button", cls := "editor-side-button", aria.label := "Swap the two picked dancers",
          span(cls := "editor-side-word", "SWAP"),
          onClick --> { _ =>
            val List(a, b) = picked.now(): @unchecked
            here(_.swapped(a, b)); toast.show(s"Swapped ${nameOf(a)} and ${nameOf(b)}")
          }))))

    val empty = section.map(_.isEmpty).distinct
    def walk = Blocking.Counts.map(c => button(typ := "button", cls := "button small count",
      cls("on") <-- current.map(_.exists(_.counts == c)), c.toString, onClick --> (_ => here(_.copy(counts = c)))))

    div(cls := "editor-frame",
      onUnmountCallback(_ => stop()),
      div(cls := "editor-head",
        div(span(cls := "editor-title", name),
          span(cls := "editor-detail", child.text <-- cur.signal.combineWith(section, part.signal, settings.signal.map(_.songTimes)).map { (i, s, p, fine) =>
            val at = cues(i).at + s.flatMap(_.parts.lift(p)).fold(0)(_.at) * sheet.beat
            val t  = if fine then fineTime(at) else time(at)
            if s.exists(_.parts.size > 1) then s"${cues(i).name} · ${letter(p)} · $t" else s"${cues(i).name} · $t"
          }),
          span(cls := "editor-status", child.text <-- status.signal)),
        Button.primary(cls := "small", "Done", onClick --> (_ => close()))),
      strip,
      div(cls := "editor-subs", cls("invisible") <-- empty, subStrip,
        button(typ := "button", cls := "strip-card empty editor-add", aria.label := "Add a formation later in this section",
          span(cls := "strip-plus", "+"), onClick --> (_ => addPart()))),
      div(cls := "editor-stage-row", stageWrap, side),
      groupChips(empty),
      div(cls := "editor-counts", cls("invisible") <-- empty,
        child <-- part.signal.combineWith(section, settings.signal.map(_.songTimes)).map((p, s, t) => (p, s.map(_.parts.map(_.at)), t)).distinct.map {
          case (0, _, _) => span(cls := "editor-counts-row", span("Walk in"), walk, span("counts"))
          case (p, ats, times) =>
            val taken = ats.getOrElse(Vector.empty)
            val mine  = taken.lift(p).getOrElse(1)
            span(cls := "editor-counts-row",
              label(cls := "editor-at", if times then "At" else "At count",
                select(aria.label := "Starts this many counts into the section",
                  {
                    val (lo, hi) = SectionSpots.startRange(taken.size, p, roomIn(cur.now()))
                    (lo to hi).toList
                  }.map(n =>
                    option(value := n.toString, if times then s"$n · ${fineTime(cues(cur.now()).at + n * sheet.beat)}" else n.toString,
                      selected := n == mine)),
                  onChange.mapToValue --> (v => v.toIntOption.foreach(startAt)))),
              span("walk"), walk)
        }),
      child <-- empty.combineWith(picked.signal.map(_.isEmpty)).distinct.map {
        // Nobody picked: the pad has nothing to move. Starting over stays behind the ⋯ on the formation's card.
        case (false, true) => div(cls := "editor-pad editor-pad-idle",
          span(cls := "trackpad-hint", b("Tap dancers on the stage"), br(), "then slide here to move them"),
          span(cls := "trackpad-hint small", "⋯ on the formation’s card: grid, copy or remove"))
        case (false, false) => Trackpad(() => settings.now().feel, () => drag(), () => toast.show("Tap a dancer on the stage first"),
          () => twist(), cls := "editor-pad", span(cls := "trackpad-hint", b("Slide anywhere here"), br(),
            child.text <-- picked.signal.combineWith(names.signal).map {
              case (List(n), _) => s"${nameOf(n)} (#$n) follows"
              case _            => "the picked dancers follow"
            }),
          span(cls := "trackpad-hint small", "two fingers turn or pinch · tap an edge to nudge"))
        case (true, _) =>
          val i = cur.now()
          div(cls := "editor-empty",
            h2(s"${cues(i).name} has no formation yet"),
            p("Start from a neighbouring one, then slide dancers into place."),
            filledBefore(i).map(j => Button(s"Copy where ${cues(j).name} ends (before)", onClick --> { _ =>
              change(cues(i).id, _ => sectionAt(j).map(_.last)); toast.show(s"Copied ${cues(j).name}") })),
            filledAfter(i).map(j => Button(s"Copy where ${cues(j).name} starts (after)", onClick --> { _ =>
              change(cues(i).id, _ => sectionAt(j).map(_.part(0))); toast.show(s"Copied ${cues(j).name}") })),
            Option.when(filledBefore(i).isEmpty && filledAfter(i).isEmpty)(Text.hint("No section has a formation yet.")),
          )
      },
      div(cls := "editor-actions",
        Button("Undo", disabled <-- history.canUndo.map(!_), onClick --> (_ => undo())),
        Button(child.text <-- playing.signal.map(if _ then "■ Stop" else "Preview"), cls("primary") <-- playing.signal,
          disabled <-- empty, onClick --> (_ => if playing.now() then stop() else preview())),
        Option.when(sound.nonEmpty)(Button(cls := "editor-icon", child.text <-- settings.signal.map(st => if st.sound then "🔊" else "🔇"),
          aria.label <-- settings.signal.map(st => if st.sound then "Music plays in previews (tap to mute)" else "Previews are silent (tap for music)"),
          aria.pressed <-- settings.signal.map(_.sound.toString),
          onClick --> { _ => stop(); setSettings(st => st.copy(sound = !st.sound)) })),
        Button(cls := "editor-icon", "⚙", aria.label := "Trackpad settings", aria.expanded <-- open.signal, onClick --> (_ => open.update(!_)))),
      div(cls := "editor-settings", cls("open") <-- open.signal, role := "dialog", aria.label := "Trackpad settings",
        label(cls := "editor-setting", "Speed",
          input(typ := "range", minAttr := "2", maxAttr := "14", stepAttr := "1", controlled(
            value <-- settings.signal.map(_.speed.toString), onInput.mapToValue --> (v => v.toIntOption.foreach(n => setSettings(_.copy(speed = n)))))),
          span(child.text <-- settings.signal.map(_.speed.toString))),
        label(cls := "editor-setting", "Fast swipes go further",
          input(typ := "checkbox", checked <-- settings.signal.map(_.boost), onClick.mapToChecked --> (c => setSettings(_.copy(boost = c))))),
        label(cls := "editor-setting", "Snap while sliding (off: on lift)",
          input(typ := "checkbox", checked <-- settings.signal.map(_.snapLive), onClick.mapToChecked --> (c => setSettings(_.copy(snapLive = c))))),
        label(cls := "editor-setting", "Song times on formations (not counts)",
          input(typ := "checkbox", checked <-- settings.signal.map(_.songTimes), onClick.mapToChecked --> (c => setSettings(_.copy(songTimes = c))))),
        label(cls := "editor-setting", "Show the section before, faintly",
          input(typ := "checkbox", checked <-- settings.signal.map(_.ghost), onClick.mapToChecked --> (c => setSettings(_.copy(ghost = c))))),
        label(cls := "editor-setting", "Turn and pinch around",
          select(aria.label := "Turn and pinch around",
            option(value := "group", "the group's middle"), option(value := "stage", "the stage's centre"),
            value <-- settings.signal.map(st => if st.aroundStage then "stage" else "group"),
            onChange.mapToValue --> (v => setSettings(_.copy(aroundStage = v == "stage"))))),
        label(cls := "editor-setting", "Turn in 15° steps",
          input(typ := "checkbox", checked <-- settings.signal.map(_.turnSnap), onClick.mapToChecked --> (c => setSettings(_.copy(turnSnap = c))))),
        label(cls := "editor-setting", "Half squares after turning or pinching",
          input(typ := "checkbox", checked <-- settings.signal.map(_.snapTwist), onClick.mapToChecked --> (c => setSettings(_.copy(snapTwist = c))))),
        label(cls := "editor-setting", "Buzz on each half square",
          input(typ := "checkbox", checked <-- settings.signal.map(_.buzz), onClick.mapToChecked --> (c => setSettings(_.copy(buzz = c))))),
        Button("Name the dancers…", onClick --> { _ => open.set(false); naming.set(true) }),
        Button("Start this piece over…", onClick --> { _ => open.set(false); stop(); startOver() }),
        a(href := "/stage-sheet.pdf", target := "_blank", "Print a stage sheet")),
      Sheet("Dancers", naming.signal, () => naming.set(false),
        Text.hint("A name shows over a dancer when they're the only one picked, and under videos for whoever picks them."),
        div(cls := "editor-names",
          Groups.order(start.teams).flatMap(t => start.teams(t).sorted.map(_.toString)).map { n =>
            label(cls := "editor-name",
              span(cls := "editor-name-dot", aria.hidden := true, styleAttr := s"background:${colourOf(n)}", n),
              span(cls := "editor-name-label", labelOf(n)),
              input(typ := "text", maxLength := Blocking.MaxDancerName, placeholder := "Name", aria.label := s"Name for ${labelOf(n)} (#$n)",
                value := names.now().getOrElse(n, ""),
                onInput.mapToValue --> { v => names.update(m => if v.trim.isEmpty then m - n else m + (n -> v)); nameLater() }))
          })).amend(cls := "editor-names-sheet"),
      Sheet("This formation", starting.signal, () => starting.set(false),
        p(cls := "editor-restart-for", child.text <-- cur.signal.combineWith(section, part.signal).map((i, s, p) =>
          (if s.exists(_.parts.size > 1) then s"${cues(i).name}, formation ${letter(p)}" else cues(i).name) + " · Undo brings the old one back")),
        restartButtons(),
        child.maybe <-- part.signal.map(p => Option.when(p > 0)(
          button(typ := "button", cls := "editor-restart editor-remove",
            div(cls := "editor-restart-picture", span("✕")),
            span(cls := "editor-restart-title", s"Remove formation ${letter(p)}"),
            span(cls := "editor-restart-detail", s"Delete it from ${cue.name}"),
            onClick --> { _ =>
              stop(); starting.set(false)
              change(cue.id, _.map(_.withoutPart(p))); goPart(p - 1)
              toast.show(s"Removed ${letter(p)} (Undo brings it back)")
            })))).amend(cls := "editor-restart-sheet"),
      toast.view,
    )
