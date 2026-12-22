package com.billding

import com.billding.platform.client.{Button, Card, Menu}
import com.billding.traffic.TrackRoad
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L._

/**
  * The controls under the road.
  *
  * Everything here is arranged around one rule: the road stays on screen. A panel of ten
  * scene buttons and four labelled sliders is most of a phone, and a control you cannot see
  * the effect of is a control you have to operate twice - once to change it and once to find
  * out what it did. So the settings are readings until you touch one, and only one of them
  * opens at a time, in a strip below a row that never changes height.
  *
  * The whole thing is a Laminar tree with no imperative updating in it: labels follow the
  * model's signals, the open panel is a Var that the markup reads, and the events go to the
  * observers in [[ButtonBehaviors]]. It is mounted with `render`, which is what makes those
  * bindings live - handing raw nodes to something else is what forced the old panel to
  * subscribe by hand and left its labels blank.
  */
case class ControlElements(buttonBehaviors: ButtonBehaviors) {

  private val model = buttonBehaviors.model

  /** A number you can change while the traffic runs, and what it currently reads. */
  private case class Dial(
    name: String,
    reading: Signal[String],
    lowest: Int,
    highest: Int,
    step: Int,
    position: Signal[Int],
    set: Observer[Int]
  )

  private val speed = Dial(
    "Speed",
    model.carSpeedText,
    20,
    80,
    5,
    model.speed.signal.map(_.toKilometersPerHour.round.toInt),
    buttonBehaviors.setSpeed
  )

  private val eagerness = Dial(
    "Eagerness",
    model.laneChangeEagernessText,
    0,
    100,
    5,
    model.laneChangeEagerness.signal.map(e => (e * 100).round.toInt),
    buttonBehaviors.setEagerness
  )

  private val politeness = Dial(
    "Politeness",
    model.politenessText,
    0,
    100,
    5,
    model.politeness.signal.map(p => (p * 100).round.toInt),
    buttonBehaviors.setPoliteness
  )

  /**
    * Deliberately the one dial that starts at nothing.
    *
    * The others adjust drivers who are being sensible; this one decides how much of the
    * traffic is not. Landing with it above zero would mean the road you first see is already
    * doing things that cannot be accounted for, which is a poor way to introduce a simulation
    * whose whole claim is that it accounts for things.
    */
  private val whimsy = Dial(
    "Whimsy",
    model.whimsyText,
    0,
    100,
    5,
    model.whimsy.signal.map(w => (w * 100).round.toInt),
    buttonBehaviors.setWhimsy
  )

  /**
    * In cars per kilometre rather than on a nought-to-a-hundred scale, because unlike the
    * others this one is a measurement of something. A road either has room for a lane change
    * or it does not, and the number where that stops being true is a number worth being able
    * to read off the control that set it.
    */
  private val density = Dial(
    "Density",
    model.densityText,
    TrackRoad.Sparsest.toInt,
    TrackRoad.Densest.toInt,
    1,
    model.density.signal.map(_.round.toInt),
    buttonBehaviors.setDensity
  )

  private val carTiming = Dial(
    "New cars",
    model.carTimingText,
    10,
    50,
    1,
    model.carTiming.signal.map(t => (t.toSeconds * 10).round.toInt),
    buttonBehaviors.setCarTiming
  )

  /** The setting that's open, if any. Only ever one. */
  private val adjusting: Var[Option[Dial]] = Var(None)

  private val choosingScene: Var[Boolean] = Var(false)

  /**
    * A ring has nowhere for new cars to arrive from, so it has no arrival timing to set.
    *
    * Taken off the scene, which changes sixty times a second, so it is reduced to the only
    * question being asked of it before anything is allowed to depend on it - otherwise the
    * controls would be rebuilt on every tick of the simulation.
    */
  private val trafficArrives: Signal[Boolean] =
    model.sceneVar.signal.map(_.sourceTiming.isDefined).distinct

  /** A street's population is whatever has driven onto it, so there is nothing there to set. */
  private val populationIsYours: Signal[Boolean] =
    model.sceneVar.signal.map(_.density.isDefined).distinct

  val layout: HtmlElement =
    div(
      cls := "controls",
      cls := tw"mx-auto flex max-w-225 flex-col gap-2 px-3 pt-2 pb-5",
      // Nothing that would let an open setting outlive the scene it belonged to.
      trafficArrives.changes --> Observer[Any](_ => adjusting.set(None)),
      // Directly under the road, because these two are the road describing itself: they sit
      // nearer the traffic they are counting than any of the controls that shape it.
      div(
        cls := tw"flex flex-wrap justify-center gap-x-6 gap-y-1",
        reading("Completed", model.completedText),
        reading("Rate", model.completionRateText)
      ),
      row(
        Button(pill, child.text <-- model.pauseText, onClick --> buttonBehaviors.togglePause),
        Button(pill, "Reset", onClick --> buttonBehaviors.resetScene),
        Button.danger(pill, "Brake a car", onClick --> buttonBehaviors.brakeOneCar),
        Button.danger(pill, "Force a lane change", onClick --> buttonBehaviors.forceLaneChange),
        Button(pill, "Scenes", aria.hasPopup := true, onClick --> (_ => choosingScene.set(true)))
      ),
      row(
        readout(speed),
        readout(eagerness),
        readout(politeness),
        readout(whimsy),
        child.maybe <-- populationIsYours.map(if (_) Some(readout(density)) else None),
        child.maybe <-- trafficArrives.map(if (_) Some(readout(carTiming)) else None)
      ),
      child.maybe <-- adjusting.signal.map(_.map(slider)),
      Menu("Scenes", choosingScene, model.currentSceneName.signal.map(current =>
        model.preloadedScenes.map(scene =>
          Menu.Item(if (current.contains(scene.name)) "✓" else "", scene.name, () => buttonBehaviors.loadScene.onNext(scene.name)))))
    )

  private def row(buttons: Modifier[HtmlElement]*): HtmlElement =
    div(cls := tw"flex flex-wrap justify-center gap-2", buttons)

  /** Small type, so the rows stay short on a phone, but still a full-size tap target. */
  private def pill: Modifier[HtmlElement] = List(cls := "small", cls := tw"min-h-11!")

  /**
    * A number the simulation is telling you, as opposed to one you are telling it.
    *
    * Not a button, and not shaped like one. Everything else in these rows can be pressed and
    * does something when it is; a reading that looked the same and did nothing would be worse
    * than one that plainly never could be.
    */
  private def reading(name: String, value: Signal[String]): HtmlElement =
    div(
      cls := tw"flex items-baseline gap-2",
      span(cls := "hint", name),
      span(cls := tw"text-xl font-semibold text-(--accent) tabular-nums", child.text <-- value)
    )

  /**
    * A setting at rest: its name, and what it says.
    *
    * This is the whole control until you touch it. Reading a value takes a glance, and a
    * glance is all a setting deserves while you are watching the traffic rather than it.
    */
  private def readout(dial: Dial): HtmlElement =
    Button(
      pill,
      cls := tw"gap-1.5",
      cls.toggle(tw"border-(--accent)! text-(--accent)!") <-- adjusting.signal.map(_.contains(dial)),
      aria.expanded <-- adjusting.signal.map(_.contains(dial)),
      onClick --> (_ => adjusting.update(open => if (open.contains(dial)) None else Some(dial))),
      span(cls := "muted", cls := tw"font-normal", dial.name),
      span(cls := tw"tabular-nums", child.text <-- dial.reading)
    )

  /**
    * The one open setting, in a strip of its own beneath the row.
    *
    * Below rather than over, because the point of opening it is to watch what it does to the
    * road, and the road is above. Dragging this never moves anything above it.
    */
  private def slider(dial: Dial): HtmlElement =
    Card(
      cls := "on",
      cls := tw"flex items-center gap-3",
      span(cls := "muted", cls := tw"text-sm", dial.name),
      input(
        tpe := "range",
        cls := tw"h-11 min-w-0 flex-1 accent-(--accent)",
        aria.label := dial.name,
        minAttr := dial.lowest.toString,
        maxAttr := dial.highest.toString,
        stepAttr := dial.step.toString,
        controlled(
          value <-- dial.position.map(_.toString),
          onInput.mapToValue.map(_.toInt) --> dial.set
        )
      ),
      span(cls := tw"min-w-18 text-right font-semibold text-(--accent) tabular-nums", child.text <-- dial.reading)
    )
}
