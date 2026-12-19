package com.billding.dance

import com.billding.platform.client.{Button, Http, Text}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*

import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.Try

/** A small map of the stage under a video or the song, with every dancer's dot gliding between the
  * piece's formations (StagePlan) in step with it. Each person picks which dot is them, and it's
  * drawn bigger. The plan is kept on the phone, so it works offline once seen.
  */
object StageMap:
  private def planKey(piece: String) = s"dance.stage.$piece"
  private def meKey(piece: String)   = s"dance.stage.me.$piece"
  private def stored(key: String) = Try(Option(dom.window.localStorage.getItem(key))).toOption.flatten
  private def store(key: String, value: String) = Try(dom.window.localStorage.setItem(key, value)): Unit

  /** Group colours come from CSS (--group-0 to --group-4): deeper shades on light pages, brighter on dark. */
  def colour(group: Int): String = s"var(--group-${group % Groups.Max})"
  /** Each dancer's colour, by the order of their group. */
  def colours(teams: Map[String, List[Int]]): Map[String, String] =
    val at = Groups.index(teams)
    teams.toList.flatMap((t, ns) => ns.map(_.toString -> colour(at(t)))).toMap
  /** An SVG fill that follows the theme (a plain fill attribute can't read a CSS variable). */
  def fill(c: String) = svg.svgAttr("style", com.raquo.laminar.codecs.StringAsIsCodec, None) := s"fill:$c"

  /** The SVG box that fits the stage, its wings and the audience label. */
  def viewBox(st: StageSize): String = s"${-st.half_width - st.wing} ${-st.half_depth - 0.3} ${2 * (st.half_width + st.wing)} ${2 * st.half_depth + 1.4}"

  /** A name over one dancer's dot, outlined in their group's colour: (name, colour, u, v), or None
    * to hide it. It sits under the dot instead when the dot is at the back of the stage.
    */
  def nameTag(st: StageSize, tag: Signal[Option[(String, String, Double, Double)]]): SvgElement =
    val S     = svg
    val width = tag.map(_.fold(1.0)(t => t._1.length * 0.29 + 0.7))
    S.g(S.cls := "stage-name-tag", S.cls("hidden") <-- tag.map(_.isEmpty),
      S.transform <-- tag.map(_.fold("") { (_, _, u, v) =>
        val below = v - 1.5 < -st.half_depth - 0.3
        s"translate($u ${if below then v + 2.2 else v})"
      }),
      S.rect(S.cls := "stage-name-pill", S.y := "-1.5", S.height := "0.8", S.rx := "0.4",
        S.x <-- width.map(w => s"${-w / 2}"), S.width <-- width.map(_.toString),
        S.svgAttr("style", com.raquo.laminar.codecs.StringAsIsCodec, None) <-- tag.map(_.fold("")(t => s"stroke:${t._2}"))),
      S.text(S.cls := "stage-name-text", S.y := "-1.1", S.textAnchor := "middle", S.dominantBaseline := "central",
        child.text <-- tag.map(_.fold("")(_._1))))

  /** The wings, the stage and its grid, then which way the audience is. */
  def floor(st: StageSize): List[SvgElement] =
    val S = svg
    val (w, d, wing) = (st.half_width, st.half_depth, st.wing)
    def grid(cross: Boolean, at: Double, from: Double, to: Double) =
      val kind = if at == 0 then "stage-centre" else "stage-grid"
      if cross then S.line(S.x1 := s"$at", S.x2 := s"$at", S.y1 := s"$from", S.y2 := s"$to", S.cls := kind)
      else S.line(S.y1 := s"$at", S.y2 := s"$at", S.x1 := s"$from", S.x2 := s"$to", S.cls := kind)
    List(
      S.rect(S.x := s"${-w - wing}", S.y := s"${-d}", S.width := s"${2 * (w + wing)}", S.height := s"${2 * d}", S.cls := "stage-wing"),
      S.rect(S.x := s"${-w}", S.y := s"${-d}", S.width := s"${2 * w}", S.height := s"${2 * d}", S.cls := "stage-floor"),
    ) ++ (math.ceil(-w).toInt to math.floor(w).toInt).map(i => grid(cross = true, i, -d, d))
      ++ (math.ceil(-d).toInt to math.floor(d).toInt).map(i => grid(cross = false, i, -w, w))
      :+ S.text(S.x := "0", S.y := s"${d + 0.8}", S.cls := "stage-audience", S.textAnchor := "middle", "audience")

  /** `clock`: seconds into the song right now, or None when there's nothing to follow. It's read on
    * every frame while the map is on screen, so the dots move smoothly even at half speed.
    */
  def view(piece: String, clock: () => Option[Double], sound: Option[FormationEditor.Sound] = None): HtmlElement =
    val sheet   = Var(stored(planKey(piece)).flatMap(_.fromJson[StageSheet].toOption).map(_.copy(canEdit = false)))
    val me      = Var(stored(meKey(piece)).getOrElse(""))
    val now     = Var(clock().getOrElse(0.0))
    val problem = Var(Option.empty[String])
    val busy    = Var(false)
    var frame   = 0

    def load(): Unit = Http.get[StageSheet](s"/api/stage/$piece").foreach {
      case Right(s) => sheet.set(Some(s)); store(planKey(piece), s.copy(canEdit = false).toJson)
      case Left(_)  => ()
    }
    def tick(): Unit =
      clock().foreach(t => if t != now.now() then now.set(t))
      frame = dom.window.requestAnimationFrame(_ => tick())

    def upload(file: dom.File): Unit =
      busy.set(true); problem.set(None)
      file.text().toFuture.flatMap(text => Http.put[StageSheet](s"/api/stage/$piece", text)).foreach { r =>
        busy.set(false)
        r match
          case Right(s) => sheet.set(Some(s)); store(planKey(piece), s.copy(canEdit = false).toJson)
          case Left(e)  => problem.set(Some(s"Formations not uploaded: $e"))
      }

    def edit(): Unit = FormationEditor.open(piece, () => load(), sound, clock())

    def uploader(label: String): HtmlElement =
      val pick = input(typ := "file", accept := ".json,application/json", display := "none",
        onChange.mapToFiles --> (_.headOption.foreach(upload)))
      span(pick, Button.quiet(child.text <-- busy.signal.map(if _ then "Uploading…" else label), disabled <-- busy.signal,
        onClick --> (_ => pick.ref.click())))

    div(cls := "stage-map",
      onMountUnmountCallback(_ => { load(); tick() }, _ => dom.window.cancelAnimationFrame(frame)),
      child <-- sheet.signal.map {
        case None => emptyNode
        case Some(StageSheet(_, None, canEdit, _)) =>
          if canEdit then div(cls := "stage-empty",
            Text.hint("Give each section of the song a formation, and the stage shows here, in step."),
            span(Button(cls := "small", "Make formations", onClick --> (_ => edit())),
              a(href := "/stage-sheet.pdf", target := "_blank", cls := "stage-print", "Print a stage sheet")),
            span(Text.muted("Or upload piece.flat.numbered.json from dance-formations:"), uploader("Upload a file")))
          else emptyNode
        case Some(StageSheet(_, Some(plan), canEdit, _)) => drawn(plan, canEdit, now.signal, me, v => { me.set(v); store(meKey(piece), v) }, () => edit())
      },
      child.maybe <-- problem.signal.map(_.map(m => Text.error(m))),
    )

  private def drawn(plan: StagePlan, canEdit: Boolean, now: Signal[Double], me: Var[String], pick: String => Unit,
      edit: () => Unit): HtmlElement =
    val S = svg
    val moment = now.map(plan.at)
    val colourOf = colours(plan.teams)
    div(
      S.svg(S.cls := "stage", S.viewBox := viewBox(plan.stage),
        S.role := "img", S.svgAttr("aria-label", com.raquo.laminar.codecs.StringAsIsCodec, None) := "The stage, seen from the audience",
        floor(plan.stage),
        plan.dancers.map { n =>
          val mine = me.signal.map(_ == n)
          S.g(S.cls := "stage-dancer", S.cls("me") <-- mine,
            S.transform <-- moment.map(_.spots(n)).map((u, v) => s"translate($u $v)"),
            S.circle(S.r <-- mine.map(if _ then "0.55" else "0.4"), fill(colourOf(n))),
            S.text(S.textAnchor := "middle", S.dominantBaseline := "central", S.cls := "stage-number", n),
          )
        },
        // Whoever "Which one are you?" names, so a dancer can follow themselves in the video.
        nameTag(plan.stage, me.signal.combineWith(moment).map((n, m) =>
          plan.nameOf(n).flatMap(name => m.spots.get(n).map((u, v) => (name, colourOf(n), u, v))))),
      ),
      div(cls := "stage-caption",
        span(cls := "stage-formation", child.text <-- moment.map(m => m.moving.filter(_ != m.formation).fold(m.formation)(to => s"${m.formation} → $to"))),
        select(cls := "stage-me", aria.label := "Which dancer are you?",
          option(value := "", "Which one are you?", selected := me.now().isEmpty),
          plan.dancers.map(n => option(value := n, plan.choice(n), selected := me.now() == n)),
          onChange.mapToValue --> pick,
        ),
        Option.when(canEdit)(Button(cls := "small", "Edit formations", onClick --> (_ => edit()))),
      ),
    )
