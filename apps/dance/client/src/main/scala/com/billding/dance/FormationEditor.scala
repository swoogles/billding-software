package com.billding.dance

import com.billding.platform.client.{Button, History, Http, Nearest, Stepper, Strip, Text, Toast, Trackpad}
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
  /** How the trackpad feels, kept on this phone. `speed`: stage squares a slide across the pad moves, halved. */
  final case class Settings(speed: Int = 4, boost: Boolean = true, snapLive: Boolean = true, ghost: Boolean = true,
      buzz: Boolean = true) derives JsonCodec:
    def feel: Trackpad.Feel = Trackpad.Feel(unitsPerWidth = speed * 2.0, boost = boost, step = 0.5, snapWhileSliding = snapLive, buzz = buzz)

  private val SettingsKey = "dance.trackpad"
  private def loadSettings = Try(Option(dom.window.localStorage.getItem(SettingsKey))).toOption.flatten
    .flatMap(_.fromJson[Settings].toOption).getOrElse(Settings())

  private type Spots = Map[String, (Double, Double)]
  private def spotsOf(s: SectionSpots): Spots = s.spots.map((d, _) => d -> s.spot(d))
  private def time(t: Double) = f"${(t / 60).toInt}%d:${(t % 60).toInt}%02d"

  /** Opens the editor over the whole page; `closed` runs when the leader is done. */
  def open(piece: String, closed: () => Unit): Unit =
    if dom.document.querySelector(".editor") == null then show(piece, closed)

  private def show(piece: String, closed: () => Unit): Unit =
    val host = dom.document.createElement("div")
    dom.document.body.appendChild(host)
    dom.document.body.classList.add("editing-formations")
    var flush: () => Unit = () => ()
    lazy val root: RootNode = render(host, view(piece, f => flush = f, () => {
      flush()
      root.unmount(); host.parentNode.removeChild(host)
      dom.document.body.classList.remove("editing-formations")
      closed()
    }))
    root: Unit

  private def view(piece: String, onFlush: (() => Unit) => Unit, close: () => Unit): HtmlElement =
    val name  = Butte.piece(piece).map(_.name).getOrElse(piece)
    val state = Var(Option.empty[Either[String, (StageSheet, MusicSheet)]])
    def load(): Unit =
      Http.get[StageSheet](s"/api/stage/$piece").zip(Http.get[MusicSheet](s"/api/music/$piece")).foreach { (a, b) =>
        state.set(Some(for s <- a; m <- b yield (s, m)))
      }
    load()
    div(cls := "editor", role := "dialog", aria.label := s"Formations for $name",
      child <-- state.signal.map {
        case None              => frame(name, "", close)(Text.muted("Loading…"))
        case Some(Left(e))     => frame(name, "", close)(Text.error(e))
        case Some(Right((sheet, music))) =>
          val cues = music.sheet.cues.sortBy(_.at)
          if cues.isEmpty then frame(name, "", close)(div(cls := "editor-start",
            Text.note("Mark this song's sections first (Practice → Music → the song's cues). Each section then gets a formation.")))
          else sheet.blocking match
            case None    => starting(piece, name, sheet, music, close, s => state.set(Some(Right((s, music)))))
            case Some(b) => editing(piece, name, b, music.sheet, onFlush, close)
      },
    )

  private def frame(name: String, detail: String, close: () => Unit)(content: Modifier[HtmlElement]*): HtmlElement =
    div(cls := "editor-frame",
      div(cls := "editor-head",
        div(span(cls := "editor-title", name), span(cls := "editor-detail", detail)),
        Button.primary(cls := "small", "Done", onClick --> (_ => close()))),
      content)

  /** No formations yet: start from an uploaded file, or from a roster in rows. */
  private def starting(piece: String, name: String, sheet: StageSheet, music: MusicSheet, close: () => Unit,
      started: StageSheet => Unit): HtmlElement =
    val problem = Var(Option.empty[String])
    val x = Var("12"); val o = Var("6")
    def save(b: Blocking): Unit = Http.put[StageSheet](s"/api/stage/$piece/blocking", b.toJson).foreach {
      case Right(s) => started(s)
      case Left(e)  => problem.set(Some(e))
    }
    val stage = sheet.plan.map(_.stage).getOrElse(StageSize(7, 5, 2))
    frame(name, "", close)(div(cls := "editor-start",
      p("Each section of the song gets a formation. Pick dancers on the stage, then slide on the pad under it to move them."),
      sheet.plan.map(plan => div(
        Button.primary("Start from the uploaded formations", onClick --> (_ => save(Blocking.from(plan, music.sheet)))),
        Text.hint("Every section starts where the uploaded file has everyone at that moment."))),
      div(cls := "editor-roster",
        label("Team X dancers", input(typ := "number", inContext(el => onInput.mapTo(el.ref.value) --> x), value <-- x.signal,
          minAttr := "0", maxAttr := "40")),
        label("Team O dancers", input(typ := "number", inContext(el => onInput.mapTo(el.ref.value) --> o), value <-- o.signal,
          minAttr := "0", maxAttr := "40")),
        Button(if sheet.plan.isEmpty then "Start" else "Start fresh instead", onClick --> { _ =>
          (x.now().toIntOption, o.now().toIntOption) match
            case (Some(a), Some(b)) if a >= 0 && b >= 0 && a + b > 0 && a + b <= Blocking.MaxDancers =>
              save(Blocking.start(stage, a, b, music.sheet.cues.sortBy(_.at).headOption))
            case _ => problem.set(Some(s"Say how many dancers are on each team (up to ${Blocking.MaxDancers} in all)."))
        })),
      child.maybe <-- problem.signal.map(_.map(Text.error(_))),
    ))

  private def editing(piece: String, name: String, start: Blocking, sheet: CueSheet, onFlush: (() => Unit) => Unit,
      close: () => Unit): HtmlElement =
    val S        = svg
    val cues     = sheet.cues.sortBy(_.at).toVector
    val stage    = start.stage
    val dancers  = start.dancers
    val teamOf   = start.teams.toList.flatMap((t, ns) => ns.map(_.toString -> t)).toMap
    val nameOf   = start.teams.toList.flatMap((t, ns) => ns.sorted.zipWithIndex.map((n, i) => n.toString -> s"$t${i + 1}")).toMap
    val blocking = Var(start)
    val cur      = Var(cues.indexWhere(c => start.sections.contains(c.id)).max(0))
    val picked   = Var(List.empty[String])
    val shown    = Var(Option.empty[Spots])   // mid-slide or mid-preview
    val from     = Var(Option.empty[Spots])   // where the picked dancers were when the finger landed
    val settings = Var(loadSettings)
    val open     = Var(false)                 // the settings sheet
    val history  = History[(String, Option[SectionSpots])]()
    val toast    = Toast()
    val status   = Var("")
    var frame    = 0

    def cue = cues(cur.now())
    def sectionAt(i: Int) = blocking.now().sections.get(cues(i).id)
    def filledBefore(i: Int) = (i - 1 to 0 by -1).find(sectionAt(_).nonEmpty)
    def filledAfter(i: Int)  = (i + 1 until cues.size).find(sectionAt(_).nonEmpty)
    val section: Signal[Option[SectionSpots]] = blocking.signal.combineWith(cur.signal).map((b, i) => b.sections.get(cues(i).id))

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
    onFlush(() => timers.keys.toList.foreach { id => timers.get(id).foreach(dom.window.clearTimeout); send(id) })

    def change(id: String, f: Option[SectionSpots] => Option[SectionSpots], remember: Boolean = true): Unit =
      val before = blocking.now().sections.get(id)
      val after  = f(before)
      if after != before then
        if remember then history.remember(id -> before)
        blocking.update(b => b.copy(sections = after.fold(b.sections - id)(s => b.sections + (id -> s))))
        later(id)
    def here(f: SectionSpots => SectionSpots): Unit = change(cue.id, _.map(f))

    def go(i: Int): Unit = { cur.set(i); shown.set(None); chooser.close() }
    def toggle(n: String): Unit = picked.update(p => if p.contains(n) then p.filterNot(_ == n) else p :+ n)
    def step(by: Int): Unit =
      val i = picked.now().lastOption.map(dancers.indexOf).getOrElse(if by > 0 then -1 else 0)
      picked.set(List(dancers((i + by + dancers.size) % dancers.size)))

    lazy val chooser: Nearest.Chooser[String] = Nearest.Chooser[String](n => n,
      n => styleAttr := s"background:${StageMap.colour(teamOf(n))};color:#111", n => picked.now().contains(n), toggle)

    // A tap on the stage picks the nearest dancer; several under the finger, and it asks which.
    def tapped(e: dom.MouseEvent, svgEl: dom.svg.SVG, wrap: dom.Element): Unit =
      sectionAt(cur.now()).foreach { s =>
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
      sectionAt(cur.now()).flatMap { s =>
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

    def preview(): Unit =
      val i = cur.now()
      (sectionAt(i), filledBefore(i).flatMap(sectionAt)) match
        case (None, _)              => toast.show("No formation here yet")
        case (_, None)              => toast.show("Nothing before this to move from")
        case (Some(to), Some(prev)) =>
          dom.window.cancelAnimationFrame(frame)
          val (a, b) = (spotsOf(prev), spotsOf(to))
          val ms = to.counts * sheet.beat * 1000
          val t0 = dom.window.performance.now()
          def tick(now: Double): Unit =
            val k = math.min(1, (now - t0) / ms)
            val e = if k < 0.5 then 2 * k * k else 1 - math.pow(-2 * k + 2, 2) / 2
            shown.set(Some(dancers.map(d => d -> (a(d)._1 + (b(d)._1 - a(d)._1) * e, a(d)._2 + (b(d)._2 - a(d)._2) * e)).toMap))
            if k < 1 then frame = dom.window.requestAnimationFrame(tick) else shown.set(None)
          toast.show(s"From ${cues(filledBefore(i).get).name}, over ${to.counts} counts")
          frame = dom.window.requestAnimationFrame(tick)

    def undo(): Unit = history.undo() match
      case None => toast.show("Nothing to undo")
      case Some((id, before)) =>
        change(id, _ => before, remember = false)
        go(cues.indexWhere(_.id == id).max(0))

    def setSettings(f: Settings => Settings): Unit =
      settings.update(f); Try(dom.window.localStorage.setItem(SettingsKey, settings.now().toJson)): Unit

    def mini(s: SectionSpots): SvgElement =
      S.svg(S.viewBox := s"${-stage.half_width - stage.wing} ${-stage.half_depth} ${2 * (stage.half_width + stage.wing)} ${2 * stage.half_depth}",
        S.rect(S.x := s"${-stage.half_width - stage.wing}", S.y := s"${-stage.half_depth}", S.width := s"${2 * (stage.half_width + stage.wing)}",
          S.height := s"${2 * stage.half_depth}", S.cls := "stage-wing"),
        S.rect(S.x := s"${-stage.half_width}", S.y := s"${-stage.half_depth}", S.width := s"${2 * stage.half_width}",
          S.height := s"${2 * stage.half_depth}", S.cls := "stage-floor"),
        dancers.map(d => S.circle(S.cx := s"${s.spot(d)._1}", S.cy := s"${s.spot(d)._2}", S.r := "0.55", S.fill := StageMap.colour(teamOf(d)))))

    val strip = Strip("Song sections", blocking.signal.map(b => cues.toList.zipWithIndex.map((c, j) => (j, c, b.sections.get(c.id)))),
      (j: Int, _: Cue, _: Option[SectionSpots]) => j, cur.signal) { (j, item) =>
      val c = cues(j)
      Strip.card(c.name, time(c.at), cur.signal.map(_ == j), item.map(_._3).distinct.map(_.map(mini)), () => go(j))
    }

    val spots: Signal[Option[Spots]] = shown.signal.combineWith(section).map((sh, s) => sh.orElse(s.map(spotsOf)))
    val ghosts: Signal[List[(Double, Double, Boolean)]] =
      blocking.signal.combineWith(cur.signal, settings.signal, from.signal, shown.signal).map { (b, i, set, fr, sh) =>
        val prev = if set.ghost && sh.isEmpty || fr.nonEmpty && set.ghost then
          (i - 1 to 0 by -1).flatMap(j => b.sections.get(cues(j).id)).headOption.filter(_ => b.sections.contains(cues(i).id))
        else None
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
          S.circle(S.r <-- isPicked.map(if _ then "0.5" else "0.42"), S.fill := StageMap.colour(teamOf(n))),
          S.text(S.textAnchor := "middle", S.dominantBaseline := "central", S.cls := "stage-number", n))
      },
    )
    stageWrap.amend(svgEl, chooser.view, onClick --> (e => tapped(e, svgEl.ref, stageWrap.ref)))

    val pickedLabel = picked.signal.map {
      case Nil       => "Tap a dot"
      case List(one) => s"${nameOf(one)} #$one"
      case several   => s"${several.size} picked"
    }
    val empty = section.map(_.isEmpty).distinct

    div(cls := "editor-frame",
      onUnmountCallback(_ => dom.window.cancelAnimationFrame(frame)),
      div(cls := "editor-head",
        div(span(cls := "editor-title", name),
          span(cls := "editor-detail", child.text <-- cur.signal.map(i => s"${cues(i).name} · ${time(cues(i).at)}")),
          span(cls := "editor-status", child.text <-- status.signal)),
        Button.primary(cls := "small", "Done", onClick --> (_ => close()))),
      strip,
      stageWrap,
      div(cls := "editor-pick", cls("invisible") <-- empty,
        Stepper("dancer", pickedLabel, () => step(-1), () => step(1)),
        child.maybe <-- picked.signal.map(p => Option.when(p.size == 2)(Button(cls := "small", "Swap", onClick --> { _ =>
          val List(a, b) = picked.now(): @unchecked
          here(_.swapped(a, b)); toast.show(s"Swapped ${nameOf(a)} and ${nameOf(b)}")
        }))),
        Button(cls := "small", "Clear", onClick --> (_ => picked.set(Nil)))),
      div(cls := "editor-counts", cls("invisible") <-- empty,
        span("Walk in"),
        Blocking.Counts.map(c => button(typ := "button", cls := "button small count",
          cls("on") <-- section.map(_.exists(_.counts == c)), c.toString, onClick --> (_ => here(_.copy(counts = c))))),
        span("counts")),
      child <-- empty.map {
        case false => Trackpad(() => settings.now().feel, () => drag(), () => toast.show("Tap a dancer on the stage first"),
          cls := "editor-pad", span(cls := "trackpad-hint", b("Slide anywhere here"), br(), "the picked dancers follow"),
          span(cls := "trackpad-hint small", "tap an edge to nudge half a square"))
        case true =>
          val i = cur.now()
          div(cls := "editor-empty",
            h2(s"${cues(i).name} has no formation yet"),
            p("Start from a neighbouring one, then slide dancers into place."),
            filledBefore(i).map(j => Button(s"Copy ${cues(j).name} (before)", onClick --> { _ =>
              change(cues(i).id, _ => sectionAt(j)); toast.show(s"Copied ${cues(j).name}") })),
            filledAfter(i).map(j => Button(s"Copy ${cues(j).name} (after)", onClick --> { _ =>
              change(cues(i).id, _ => sectionAt(j)); toast.show(s"Copied ${cues(j).name}") })),
            Option.when(filledBefore(i).isEmpty && filledAfter(i).isEmpty)(Text.hint("No section has a formation yet.")),
          )
      },
      div(cls := "editor-actions",
        Button("Undo", disabled <-- history.canUndo.map(!_), onClick --> (_ => undo())),
        Button("Mirror", disabled <-- empty, onClick --> { _ =>
          val who = if picked.now().isEmpty then dancers else picked.now()
          here(_.mirrored(who)); toast.show(if picked.now().isEmpty then "Mirrored everyone" else "Mirrored the picked dancers")
        }),
        Button("Preview", disabled <-- empty, onClick --> (_ => preview())),
        Button("⚙", aria.label := "Trackpad settings", aria.expanded <-- open.signal, onClick --> (_ => open.update(!_)))),
      div(cls := "editor-settings", cls("open") <-- open.signal, role := "dialog", aria.label := "Trackpad settings",
        label(cls := "editor-setting", "Speed",
          input(typ := "range", minAttr := "2", maxAttr := "14", stepAttr := "1", controlled(
            value <-- settings.signal.map(_.speed.toString), onInput.mapToValue --> (v => v.toIntOption.foreach(n => setSettings(_.copy(speed = n)))))),
          span(child.text <-- settings.signal.map(_.speed.toString))),
        label(cls := "editor-setting", "Fast swipes go further",
          input(typ := "checkbox", checked <-- settings.signal.map(_.boost), onClick.mapToChecked --> (c => setSettings(_.copy(boost = c))))),
        label(cls := "editor-setting", "Snap while sliding (off: on lift)",
          input(typ := "checkbox", checked <-- settings.signal.map(_.snapLive), onClick.mapToChecked --> (c => setSettings(_.copy(snapLive = c))))),
        label(cls := "editor-setting", "Show the section before, faintly",
          input(typ := "checkbox", checked <-- settings.signal.map(_.ghost), onClick.mapToChecked --> (c => setSettings(_.copy(ghost = c))))),
        label(cls := "editor-setting", "Buzz on each half square",
          input(typ := "checkbox", checked <-- settings.signal.map(_.buzz), onClick.mapToChecked --> (c => setSettings(_.copy(buzz = c))))),
        Button.danger("Empty this section", disabled <-- empty, onClick --> { _ =>
          change(cue.id, _ => None); open.set(false); toast.show(s"${cue.name} emptied (Undo brings it back)")
        }),
        a(href := "/stage-sheet.pdf", target := "_blank", "Print a stage sheet")),
      toast.view,
    )
