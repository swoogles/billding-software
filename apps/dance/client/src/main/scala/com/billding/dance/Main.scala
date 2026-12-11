package com.billding.dance

import com.billding.platform.client.{AppBar, Button, Dialog, Field, Http, Notice, Pwa, Text}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.scalajs.js
import scala.util.Try

/** Formations: a list of pieces, and an editor where X's and O's are dragged around the stage,
  * one formation at a time. Saved to the server as you go (kept on the device while offline), and
  * downloadable as the dance-formations tools' piece.json.
  */
object Main:

  final case class PieceView(id: String, title: String, version: Int, updatedAt: String, updatedBy: String, piece: Piece) derives JsonCodec
  final case class PieceSummary(id: String, title: String, version: Int, updatedAt: String, updatedBy: String, formations: Int) derives JsonCodec
  final case class SavePiece(title: String, piece: Piece, base: Option[Int] = None) derives JsonCodec

  def main(args: Array[String]): Unit =
    Pwa.Offline.register()
    val root = Option(dom.document.getElementById("app")).getOrElse(dom.document.body)
    render(root, page)

  private def page: HtmlElement =
    dom.window.location.pathname.split("/").toList.filter(_.nonEmpty) match
      case List("piece", id) => Editor(id).view
      case _                 => Home.view

  // ------------------------------------------------------------------------------------------
  // The list of pieces
  // ------------------------------------------------------------------------------------------

  object Home:
    private val pieces  = Var(Option.empty[Either[String, List[PieceSummary]]])
    private val notice  = Notice()
    private val newTitle = Var("")
    private val pasted  = Var("")
    private val busy    = Var(false)

    private def load(): Unit = Http.get[List[PieceSummary]]("/api/pieces").foreach(r => pieces.set(Some(r)))

    private def create(piece: Piece, name: String): Unit =
      busy.set(true)
      Http.post[PieceView]("/api/pieces", SavePiece(name, piece).toJson).foreach { r =>
        busy.set(false)
        r match
          case Right(v)  => dom.window.location.href = s"/piece/${v.id}"
          case Left(err) => notice.fail(err)
      }

    private def importPiece(text: String): Unit =
      text.fromJson[Piece] match
        case Left(err) => notice.fail(s"That isn't a piece.json the app can read ($err). Use piece.flat.json if the piece uses shapes or 'like'.")
        case Right(p) =>
          Piece.problems(p) match
            case Nil => create(p, Option(newTitle.now().trim).filter(_.nonEmpty).getOrElse("Imported piece"))
            case ps  => notice.fail(ps.take(3).mkString("; "))

    def view: HtmlElement =
      load()
      div(
        AppBar("Formations"),
        mainTag(
          cls := "home",
          h1("Formations"),
          Text.muted("Sketch where everyone stands. X's are blue, O's orange; drag them around, add the next formation, and play it through."),
          notice.view,
          child <-- pieces.signal.map {
            case None             => Text.muted("Loading…")
            case Some(Left(err))  => Text.error(err)
            case Some(Right(Nil)) => Text.muted("No pieces yet.")
            case Some(Right(ps))  =>
              ul(cls := "pieces", ps.map { p =>
                li(a(href := s"/piece/${p.id}", cls := "piece-link", strong(p.title),
                  span(cls := "muted", s" · ${p.formations} formation${if p.formations == 1 then "" else "s"} · changed ${when(p.updatedAt)} by ${who(p.updatedBy)}")))
              })
          },
          h2("Start a piece"),
          Field("Title", input(typ := "text", placeholder := "Uprising", controlled(value <-- newTitle.signal, onInput.mapToValue --> newTitle.writer))),
          div(cls := "actions",
            Button.primary("Start with two lines", disabled <-- busy.signal,
              onClick --> (_ => create(Piece.starter(), Option(newTitle.now().trim).filter(_.nonEmpty).getOrElse("New piece")))),
          ),
          detailsTag(
            summaryTag("Import a piece.json"),
            Text.hint("Paste the JSON from the dance-formations tools (piece.json, or piece.flat.json when it uses shapes), or pick the file."),
            textArea(rows := 6, cls := "paste", placeholder := "{\"stage\": …, \"teams\": …, \"formations\": […]}",
              controlled(value <-- pasted.signal, onInput.mapToValue --> pasted.writer)),
            div(cls := "actions",
              Button("Import pasted JSON", disabled <-- busy.signal, onClick --> (_ => importPiece(pasted.now()))),
              label(cls := "button", "Choose a file…",
                input(typ := "file", accept := ".json,application/json", display := "none",
                  inContext(el => onChange --> { _ =>
                    Option(el.ref.files).flatMap(fs => Option(fs(0))).foreach(f => f.text().toFuture.foreach(importPiece))
                  }))),
            ),
          ),
        ),
      )

  private def who(email: String) = email.takeWhile(_ != '@')

  private def when(iso: String): String =
    Try(new js.Date(iso)).toOption.filter(d => !d.getTime().isNaN).map(_.toLocaleString()).getOrElse(iso)

  // ------------------------------------------------------------------------------------------
  // The editor
  // ------------------------------------------------------------------------------------------

  enum SaveState:
    case Loading
    case Saved
    case Saving
    case Waiting
    case Offline
    case Conflict(message: String)
    case Failed(message: String)

  /** Who moves when a dancer is dragged: just them, their team, or everyone. */
  enum Group(val label: String):
    case One  extends Group("One dancer")
    case Team extends Group("Their team")
    case All  extends Group("Everyone")

  final class Editor(id: String):
    private val DraftKey = s"dance.draft.$id"

    private val pieceTitle = Var("")
    private val piece    = Var(Piece.starter())
    private val version  = Var(0)
    private val selected = Var(0)
    private val state    = Var[SaveState](SaveState.Loading)
    private val group    = Var[Group](Group.One)
    private val ghost    = Var(false)
    private val playing  = Var(Option.empty[(Double, Map[String, List[List[Double]]], String)])
    private val notice   = Notice()

    private var saveTimer: Option[Int] = None
    private var inFlight               = false
    private var again                  = false

    private def current: Formation = piece.now().formations(selected.now().min(piece.now().formations.size - 1))

    // ---- Loading and saving ----

    private def load(): Unit =
      Http.get[PieceView](s"/api/pieces/$id").foreach {
        case Right(v) =>
          val draft = Option(dom.window.localStorage.getItem(DraftKey)).flatMap(_.fromJson[SavePiece].toOption)
          draft match
            case Some(d) if d.base.contains(v.version) && (d.piece != v.piece || d.title != v.title) =>
              // Changes made here while offline, on top of what's on the server: keep them and save.
              show(v.version, d.title, d.piece); changed()
            case Some(d) if d.base.exists(_ < v.version) =>
              show(v.version, v.title, v.piece)
              state.set(SaveState.Conflict(s"${who(v.updatedBy)} saved this piece while your changes here were waiting to be sent."))
              keepDraft = Some(d)
            case _ =>
              dom.window.localStorage.removeItem(DraftKey)
              show(v.version, v.title, v.piece); state.set(SaveState.Saved)
        case Left(err) =>
          Option(dom.window.localStorage.getItem(DraftKey)).flatMap(_.fromJson[SavePiece].toOption) match
            case Some(d) =>
              show(d.base.getOrElse(0), d.title, d.piece); state.set(SaveState.Offline)
            case None => state.set(SaveState.Failed(err))
      }

    /** A draft from this device that lost to someone else's save, until it's kept or dropped. */
    private var keepDraft = Option.empty[SavePiece]

    private def show(v: Int, t: String, p: Piece): Unit =
      version.set(v); pieceTitle.set(t); piece.set(p)
      selected.update(_.min(p.formations.size - 1).max(0))

    /** Something changed: keep it on this device now, and send it shortly. */
    private def changed(): Unit =
      dom.window.localStorage.setItem(DraftKey, SavePiece(pieceTitle.now(), piece.now(), Some(version.now())).toJson)
      state.now() match
        case SaveState.Conflict(_) => ()
        case _ => state.set(SaveState.Waiting)
      saveTimer.foreach(dom.window.clearTimeout)
      saveTimer = Some(dom.window.setTimeout(() => save(), 1200))

    private def save(): Unit =
      state.now() match
        case SaveState.Conflict(_) => ()
        case _ if inFlight => again = true
        case _ =>
          inFlight = true
          state.set(SaveState.Saving)
          val sent = SavePiece(pieceTitle.now(), piece.now(), Some(version.now()))
          put(sent).foreach { result =>
            inFlight = false
            result match
              case Right(v) =>
                version.set(v.version)
                val now = SavePiece(pieceTitle.now(), piece.now(), Some(v.version))
                if now.piece == sent.piece && now.title == sent.title then
                  dom.window.localStorage.removeItem(DraftKey); state.set(SaveState.Saved)
                else
                  dom.window.localStorage.setItem(DraftKey, now.toJson); save()
              case Left((409, msg)) => state.set(SaveState.Conflict(msg))
              case Left((0, _))     => state.set(SaveState.Offline)
              case Left((_, msg))   => state.set(SaveState.Failed(msg))
            if again then { again = false; save() }
          }

    /** PUT, keeping the status: 409 means someone else saved first, 0 that the server wasn't reached. */
    private def put(body: SavePiece): Future[Either[(Int, String), PieceView]] =
      val init = new dom.RequestInit {}
      init.method = dom.HttpMethod.PUT
      init.headers = js.Dictionary("Content-Type" -> "application/json")
      init.body = body.toJson
      dom.fetch(s"/api/pieces/$id", init).toFuture
        .flatMap(r => r.text().toFuture.map(t => (r.ok, r.status, t)))
        .map { (ok, status, text) =>
          if ok then text.fromJson[PieceView].left.map(_ => (500, "The server's reply was odd. Reload and try again."))
          else Left((status, text.fromJson[Map[String, String]].toOption.flatMap(_.get("error")).getOrElse(s"Saving failed ($status).")))
        }
        .recover(_ => Left((0, "offline")))

    /** After a conflict: take what's on the server, dropping the changes made here. */
    private def takeTheirs(): Unit =
      dom.window.localStorage.removeItem(DraftKey); keepDraft = None
      state.set(SaveState.Loading); load()

    /** After a conflict: save the changes made here over the server's newer version. */
    private def keepMine(): Unit =
      Http.get[PieceView](s"/api/pieces/$id").foreach {
        case Right(v) =>
          val mine = keepDraft.getOrElse(SavePiece(pieceTitle.now(), piece.now()))
          keepDraft = None
          show(v.version, mine.title, mine.piece)
          state.set(SaveState.Waiting); save()
        case Left(err) => notice.fail(err)
      }

    // ---- Editing ----

    private def edit(f: Formation => Formation): Unit =
      val i = selected.now()
      piece.update(p => p.copy(formations = p.formations.updated(i, f(p.formations(i)))))
      changed()

    private def editPiece(f: Piece => Piece, select: Int => Int = identity): Unit =
      piece.update(f)
      selected.update(i => select(i).max(0).min(piece.now().formations.size - 1))
      changed()

    private def addAfter(): Unit =
      val f    = current
      val name = nextName(f.name, piece.now().formations.map(_.name).toSet)
      editPiece(p => p.copy(formations = p.formations.patch(selected.now() + 1, List(f.copy(name = name, note = None)), 0)), _ + 1)

    private def deleteCurrent(): Unit =
      if piece.now().formations.size == 1 then notice.fail("A piece needs at least one formation.")
      else Dialog.confirm(s"Delete formation ${current.name}?", yes = "Delete", danger = true) {
        editPiece(p => p.copy(formations = p.formations.patch(selected.now(), Nil, 1)), i => if i >= piece.now().formations.size - 1 then i - 1 else i)
      }

    private def moveBy(d: Int): Unit =
      val i = selected.now(); val j = i + d
      if j >= 0 && j < piece.now().formations.size then
        editPiece(p => p.copy(formations = p.formations.updated(i, p.formations(j)).updated(j, p.formations(i))), _ => j)

    /** Mirror left/right or front/back: the group being moved, or everyone when moving one dancer. */
    private def reflect(u: Boolean): Unit =
      val teams = group.now() match
        case Group.All | Group.One => piece.now().teamNames
        case Group.Team            => List(lastTeam)
      edit(f => teams.foldLeft(f)((f, t) => f.withTeam(t, f.team(t).map(s => if u then (-s(0)) :: s.tail else s(0) :: (-s(1)) :: s.drop(2)))))

    private var lastTeam = "X"

    // ---- Dragging ----

    private final case class Drag(team: String, index: Int, start: (Double, Double), from: Formation)
    private var drag = Option.empty[Drag]

    private def stagePoint(svgEl: dom.svg.SVG, e: dom.PointerEvent): (Double, Double) =
      val pt = svgEl.createSVGPoint()
      pt.x = e.clientX; pt.y = e.clientY
      val p = pt.matrixTransform(svgEl.getScreenCTM().inverse())
      (p.x, p.y)

    private def nearest(f: Formation, at: (Double, Double)): Option[(String, Int)] =
      val all = piece.now().teamNames.flatMap(t => f.team(t).zipWithIndex.map((s, i) => (t, i, math.hypot(s(0) - at._1, s(1) - at._2))))
      all.filter(_._3 < 0.75).sortBy(_._3).headOption.map(x => (x._1, x._2))

    private def onDown(svgEl: dom.svg.SVG, e: dom.PointerEvent): Unit =
      if playing.now().isEmpty then
        val at = stagePoint(svgEl, e)
        nearest(current, at).foreach { (t, i) =>
          e.preventDefault()
          svgEl.setPointerCapture(e.pointerId)
          lastTeam = t
          drag = Some(Drag(t, i, at, current))
        }

    private def onMove(svgEl: dom.svg.SVG, e: dom.PointerEvent): Unit =
      drag.foreach { d =>
        val at  = stagePoint(svgEl, e)
        val st  = piece.now().stage
        val du  = at._1 - d.start._1
        val dv  = at._2 - d.start._2
        val lim = st.half_width + st.wing
        def moved(s: List[Double]) =
          st.snapTo((s(0) + du).max(-lim).min(lim)) :: st.snapTo((s(1) + dv).max(-st.half_depth).min(st.half_depth)) :: s.drop(2)
        val next = group.now() match
          case Group.One  => d.from.withTeam(d.team, d.from.team(d.team).updated(d.index, moved(d.from.team(d.team)(d.index))))
          case Group.Team => d.from.withTeam(d.team, d.from.team(d.team).map(moved))
          case Group.All  => piece.now().teamNames.foldLeft(d.from)((f, t) => f.withTeam(t, f.team(t).map(moved)))
        val i = selected.now()
        if next != piece.now().formations(i) then piece.update(p => p.copy(formations = p.formations.updated(i, next)))
      }

    private def onUp(): Unit =
      drag.foreach(d => if piece.now().formations(selected.now()) != d.from then changed())
      drag = None

    // ---- Playing it through ----

    private var frame: Option[Int] = None

    private def play(): Unit =
      val p     = piece.now()
      val start = selected.now()
      val fs    = p.formations.drop(start)
      val times = fs.map(f => (f.hold.seconds(p.beat_seconds).getOrElse(0.0), f.transition.seconds(p.beat_seconds).getOrElse(0.0)))
      // Each team walks the shortest way from one formation to the next, as the tools number them.
      val walks = fs.zip(fs.drop(1)).map((a, b) => p.teamNames.map(t => t -> Matching.walk(a.team(t), b.team(t))).toMap)
      val total = times.dropRight(1).map((h, m) => h + m).sum + times.lastOption.map(_._1).getOrElse(0.0)
      val t0    = dom.window.performance.now()
      def at(t: Double): (Map[String, List[List[Double]]], String) =
        // Dancers carry their place in the first formation through every walk.
        var order = p.teamNames.map(tn => tn -> fs.head.team(tn).indices.toVector).toMap
        var clock = 0.0
        var k     = 0
        var result: Option[(Map[String, List[List[Double]]], String)] = None
        while result.isEmpty do
          val (hold, move) = times(k)
          val here         = p.teamNames.map(tn => tn -> order(tn).map(i => fs(k).team(tn)(i).take(2)).toList).toMap
          if t < clock + hold || k == fs.size - 1 then result = Some((here, fs(k).name))
          else if t < clock + hold + move then
            val f   = (t - clock - hold) / move
            val nxt = p.teamNames.map(tn => tn -> order(tn).map(i => fs(k + 1).team(tn)(walks(k)(tn)(i)).take(2)).toList).toMap
            val mid = p.teamNames.map(tn => tn -> here(tn).zip(nxt(tn)).map((a, b) => List(a(0) + (b(0) - a(0)) * f, a(1) + (b(1) - a(1)) * f))).toMap
            result = Some((mid, s"${fs(k).name} → ${fs(k + 1).name}"))
          else
            order = p.teamNames.map(tn => tn -> order(tn).map(i => walks(k)(tn)(i))).toMap
            clock += hold + move
            k += 1
        result.get
      def tick(now: Double): Unit =
        val t = (now - t0) / 1000
        if t > total then stop()
        else
          val (spots, label) = at(t)
          playing.set(Some((t, spots, label)))
          frame = Some(dom.window.requestAnimationFrame((t: Double) => tick(t)))
      frame = Some(dom.window.requestAnimationFrame((t: Double) => tick(t)))

    private def stop(): Unit =
      frame.foreach(dom.window.cancelAnimationFrame); frame = None
      playing.set(None)

    // ---- Exporting ----

    private def copyJson(): Unit =
      val nav = dom.window.navigator.asInstanceOf[js.Dynamic]
      if js.isUndefined(nav.clipboard) then notice.fail("This browser can't copy; use Download instead.")
      else
        nav.clipboard.writeText(piece.now().toJsonPretty).asInstanceOf[js.Promise[Unit]].toFuture
          .map(_ => notice.ok("Copied. Paste it into piece.json, or send it to Bill."))
          .recover(_ => notice.fail("Copying didn't work; use Download instead."))

    // ---- The page ----

    def view: HtmlElement =
      load()
      dom.window.addEventListener("online", (_: dom.Event) => if state.now() == SaveState.Offline then save())
      dom.window.addEventListener("beforeunload", (e: dom.BeforeUnloadEvent) =>
        state.now() match
          case SaveState.Saved | SaveState.Loading => ()
          case _ => e.preventDefault(); e.returnValue = ""
      )
      val settled = state.signal.map(s => s == SaveState.Saved || s == SaveState.Loading)
      div(
        AppBar.guarded("Formations", settled),
        mainTag(
          cls := "editor",
          div(cls := "top",
            a(href := "/", cls := "back", "‹ Pieces"),
            input(typ := "text", cls := "title", aria.label := "Piece title",
              controlled(value <-- pieceTitle.signal, onInput.mapToValue --> { t => pieceTitle.set(t); changed() })),
            child <-- state.signal.map(statusView),
          ),
          notice.view,
          child <-- state.signal.map {
            case SaveState.Conflict(msg) =>
              div(cls := "conflict card", p(msg),
                div(cls := "actions",
                  Button("Use their version", onClick --> (_ => takeTheirs())),
                  Button.danger("Keep mine (replace theirs)", onClick --> (_ => keepMine())),
                ))
            case SaveState.Failed(msg) => Text.error(msg)
            case _ => emptyNode
          },
          strip,
          stageView,
          tools,
        ),
      )

    private def statusView(s: SaveState): HtmlElement =
      s match
        case SaveState.Loading     => span(cls := "pill", "Loading…")
        case SaveState.Saved       => span(cls := "pill good", "Saved")
        case SaveState.Saving      => span(cls := "pill waiting", "Saving…")
        case SaveState.Waiting     => span(cls := "pill waiting", "Changed")
        case SaveState.Offline     => span(cls := "pill waiting", title := "Kept on this device; sent when you're back online", "Saved on this device")
        case SaveState.Conflict(_) => span(cls := "pill", "Not saved")
        case SaveState.Failed(_)   => span(cls := "pill", "Not saved")

    /** Every formation, small, in order: tap one to edit it. */
    private def strip: HtmlElement =
      div(cls := "strip",
        children <-- piece.signal.combineWith(selected.signal).map { (p, sel) =>
          p.formations.zipWithIndex.map { (f, i) =>
            button(typ := "button", cls := (if i == sel then "thumb on" else "thumb"),
              onClick --> (_ => { stop(); selected.set(i) }),
              thumbSvg(p, f), span(cls := "thumb-name", f.name))
          }
        },
        button(typ := "button", cls := "thumb add", title := "Add the next formation (a copy of this one)", onClick --> (_ => addAfter()), "+"),
      )

    private val TeamColor = Map("X" -> "var(--team-x)", "O" -> "var(--team-o)")

    private def thumbSvg(p: Piece, f: Formation): SvgElement =
      val w = p.stage.half_width + p.stage.wing
      val d = p.stage.half_depth
      svg.svg(
        svg.viewBox := s"${-w} ${-d} ${2 * w} ${2 * d}", svg.cls := "thumb-svg",
        svg.rect(svg.x := s"${-p.stage.half_width}", svg.y := s"${-d}", svg.width := s"${2 * p.stage.half_width}", svg.height := s"${2 * d}", svg.cls := "floor"),
        p.teamNames.flatMap(t => f.team(t).map(s => svg.circle(svg.cx := s"${s(0)}", svg.cy := s"${s(1)}", svg.r := "0.45", svg.fill := TeamColor(t)))),
      )

    /** The stage: backstage at the top, the audience at the bottom, the wings grey. */
    private def stageView: HtmlElement =
      val st = piece.now().stage
      val w  = st.half_width + st.wing
      val d  = st.half_depth
      val m  = 1.5
      div(cls := "stage-wrap",
        svg.svg(
          svg.viewBox := s"${-w - 0.3} ${-d - m} ${2 * w + 0.6} ${2 * d + 2 * m}", svg.cls := "stage",
          inContext { el =>
            val s = el.ref.asInstanceOf[dom.svg.SVG]
            Seq(
              onPointerDown --> (e => onDown(s, e)),
              onPointerMove --> (e => onMove(s, e)),
              onPointerUp --> (_ => onUp()),
              onPointerCancel --> (_ => onUp()),
            )
          },
          svg.rect(svg.x := s"${-w}", svg.y := s"${-d}", svg.width := s"${2 * w}", svg.height := s"${2 * d}", svg.cls := "wings"),
          svg.rect(svg.x := s"${-st.half_width}", svg.y := s"${-d}", svg.width := s"${2 * st.half_width}", svg.height := s"${2 * d}", svg.cls := "floor"),
          (-w.toInt to w.toInt).map(x => svg.line(svg.x1 := s"$x", svg.x2 := s"$x", svg.y1 := s"${-d}", svg.y2 := s"$d", svg.cls := (if x == 0 then "axis" else "gridline"))),
          (-d.toInt to d.toInt).map(y => svg.line(svg.x1 := s"${-w}", svg.x2 := s"$w", svg.y1 := s"$y", svg.y2 := s"$y", svg.cls := (if y == 0 then "axis" else "gridline"))),
          (-w.toInt to w.toInt).filter(_ != 0).map(x => svg.text(svg.x := s"$x", svg.y := s"${d + 0.6}", svg.cls := "num", s"${x.abs}")),
          svg.text(svg.x := "0", svg.y := s"${-d - 0.35}", svg.cls := "label", "BACKSTAGE"),
          svg.text(svg.x := "0", svg.y := s"${d + 1.3}", svg.cls := "label", "AUDIENCE"),
          svg.g(children <-- ghost.signal.combineWith(piece.signal, selected.signal, playing.signal).map { (on, p, i, pl) =>
            if !on || i == 0 || pl.nonEmpty then Nil
            else p.teamNames.flatMap(t => p.formations(i - 1).team(t).map(s =>
              svg.circle(svg.cx := s"${s(0)}", svg.cy := s"${s(1)}", svg.r := "0.26", svg.cls := s"ghost ghost-$t")))
          }),
          svg.g(children <-- piece.signal.combineWith(selected.signal, playing.signal).map { (p, i, pl) =>
            val spots = pl.map(_._2).getOrElse(p.teamNames.map(t => t -> p.formations(i.min(p.formations.size - 1)).team(t)).toMap)
            p.teamNames.flatMap(t => spots.getOrElse(t, Nil).map(s =>
              svg.g(svg.cls := s"dancer dancer-$t",
                svg.circle(svg.cx := s"${s(0)}", svg.cy := s"${s(1)}", svg.r := "0.3", svg.fill := TeamColor(t)),
                svg.text(svg.x := s"${s(0)}", svg.y := s"${s(1) + 0.11}", svg.cls := "glyph", if s.size > 2 then s"${s(2).toInt}" else t),
              )))
          }),
        ),
        child <-- playing.signal.map {
          case Some((t, _, label)) => div(cls := "now-playing", f"$t%.1f s · $label")
          case None => emptyNode
        },
      )

    private def tools: HtmlElement =
      div(cls := "tools",
        div(cls := "row",
          Button.primary(child.text <-- playing.signal.map(p => if p.isEmpty then "▶ Play from here" else "■ Stop"),
            onClick --> (_ => if playing.now().isEmpty then play() else stop())),
          label(cls := "check", input(typ := "checkbox", controlled(checked <-- ghost.signal, onClick.mapToChecked --> ghost.writer)), " Show previous"),
        ),
        div(cls := "row",
          span(cls := "muted", "Drag moves:"),
          Group.values.toList.map(g =>
            label(cls := "radio", input(typ := "radio", nameAttr := "group", checked <-- group.signal.map(_ == g), onChange --> (_ => group.set(g))), " ", g.label)),
        ),
        div(cls := "row",
          Button("Mirror ↔", title := "Swap left and right", onClick --> (_ => reflect(u = true))),
          Button("Flip ↕", title := "Swap front and back", onClick --> (_ => reflect(u = false))),
        ),
        child <-- selected.signal.combineWith(piece.signal).map((i, p) => formationFields(i, p)),
        div(cls := "row",
          Button("◀ Earlier", onClick --> (_ => moveBy(-1))),
          Button("Later ▶", onClick --> (_ => moveBy(1))),
          Button("+ Add next", onClick --> (_ => addAfter())),
          Button.danger("Delete", onClick --> (_ => deleteCurrent())),
        ),
        h2("Send it on"),
        Text.hint("Bill's tools number the dancers (each takes the shortest walk) and build the Choreographic file from this."),
        div(cls := "row",
          a(cls := "button", href := s"/api/pieces/$id/piece.json", "Download piece.json"),
          Button("Copy JSON", onClick --> (_ => copyJson())),
        ),
      )

    private def formationFields(i: Int, p: Piece): HtmlElement =
      val f = p.formations(i.min(p.formations.size - 1))
      def timing(what: String, t: Timing) =
        t.seconds(p.beat_seconds).fold("not a time")(s => f"= $s%.2f s")
      div(cls := "fields",
        Field("Formation", input(typ := "text", value := f.name, onChange.mapToValue --> (v => edit(_.copy(name = v.trim))))),
        Field("Hold", input(typ := "text", value := f.hold.text, onChange.mapToValue --> (v => edit(_.copy(hold = Timing(v))))),
          hint = s"counts (4c), eights (1e) or seconds · ${timing("hold", f.hold)}"),
        Field("Move to next", input(typ := "text", value := f.transition.text, onChange.mapToValue --> (v => edit(_.copy(transition = Timing(v))))),
          hint = timing("move", f.transition)),
        Field("Note", input(typ := "text", value := f.note.getOrElse(""), onChange.mapToValue --> (v => edit(_.copy(note = Option(v.trim).filter(_.nonEmpty)))))),
      )

  /** "1a" -> "1b", "Opening" -> "Opening 2", "Opening 2" -> "Opening 3", skipping names in use. */
  def nextName(name: String, taken: Set[String]): String =
    val candidates: LazyList[String] =
      if name.nonEmpty && name.last.isLetter && name.init.nonEmpty && name.init.forall(_.isDigit) then
        LazyList.iterate((name.last + 1).toChar)(c => (c + 1).toChar).takeWhile(_ <= 'z').map(c => s"${name.init}$c") #:::
          LazyList.from(2).map(n => s"$name $n")
      else
        val (base, n) = name.split(" ").toList match
          case init :+ last if init.nonEmpty && last.forall(_.isDigit) => (init.mkString(" "), last.toInt + 1)
          case _ => (name, 2)
        LazyList.from(n).map(k => s"$base $k")
    candidates.find(c => !taken.contains(c)).getOrElse(s"$name copy")
