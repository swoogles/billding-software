package crestedbutte

import com.billding.platform.client.Dates
import com.billding.time.WallTime
import com.raquo.laminar.api.L.*
import crestedbutte.pwa.Persistence

/** The trip on screen and what can be done to it. It saves itself as a draft on every change; a
  * saved trip changes only when it's saved.
  */
final class Trip(db: Persistence, today: () => String):
  val plan: Var[Plan] = Var(
    db.getDraft.map(_.plan).orElse(db.getCurrentSavedPlan.map(_.plan)).orElse(db.getCurrentPlan).getOrElse(Plan(Seq.empty)),
  )

  /** The saved trip this one came from, if any, and its plan as it was then. */
  val saved: Var[Option[SavedPlan]] =
    Var(db.getDraft.fold(db.getCurrentSavedPlan)(_.savedPlanId.flatMap(db.getSavedPlan)))
  private val original: Var[Option[Plan]] = Var(saved.now().map(_.plan))

  val locked: Var[Boolean]             = Var(db.getScheduleLocked)
  val date: Var[String]                = Var(db.getDraft.map(_.date).getOrElse(today()))
  val hasSaved: Var[Boolean]           = Var(db.hasSavedPlans)
  val notice: Var[Option[String]]      = Var(None)
  val undo: Var[Option[(Plan, String)]] = Var(None)

  /** Picking a ride to add; with `browsing`, picking among the saved trips instead. */
  val adding: Var[Boolean]   = Var(plan.now().l.isEmpty)
  val browsing: Var[Boolean] = Var(false)

  private var now = WallTime("00:00")

  val label: Signal[String]  = saved.signal.map(_.fold("Unsaved Trip")(_.displayName))
  /** NOTE: a segment's id counts too: one made anew without a real change would show as unsaved. */
  val dirty: Signal[Boolean] = saved.signal.combineWith(plan.signal, original.signal).map((s, p, o) => s.isDefined && o.exists(_ != p))
  val isEmpty: Signal[Boolean] = plan.signal.map(_.l.isEmpty)

  /** Keeps the clock current, and the device's copy of all this. */
  def keep(clock: Signal[WallTime]): Modifier[HtmlElement] = Seq[Modifier[HtmlElement]](
    clock --> { t => now = t },
    plan.signal.combineWith(saved.signal, date.signal) --> ((p, s, d) => db.saveDraft(p, s.map(_.id), d)),
    locked.signal.changes --> (db.setScheduleLocked(_)),
    saved.signal.changes --> (_.fold(db.clearCurrentSavedPlanId())(s => db.setCurrentSavedPlanId(s.id))),
  )

  // --- the rides in it ---------------------------------------------------------------------

  /** Whether a bus still goes from `start` to `end` after the rides so far. */
  def reaches(start: Location, end: Location, at: WallTime): Boolean = TripPlanning.next(start, end, plan.now(), at).isDefined

  def add(start: Location, end: Location): Boolean =
    TripPlanning.next(start, end, plan.now(), now).map { ride =>
      if plan.now().l.isEmpty then date.set(today())
      plan.update(p => p.copy(l = p.l :+ ride))
      adding.set(false)
    }.isDefined

  /** From the last stop to the first. */
  def addReturn(): Unit =
    for first <- plan.now().l.headOption; last <- plan.now().l.lastOption do
      if !add(last.end.l, first.start.l) then notice.set(Some("No matching return departure remains today. Your trip has not changed."))

  def remove(ride: RouteSegment): Unit =
    undo.set(Some((plan.now(), date.now())))
    locked.set(false)
    plan.update(p => p.copy(l = p.l.filterNot(_ == ride)))
    if plan.now().l.isEmpty then adding.set(true)

  /** The same ride at another time. */
  def retime(ride: RouteSegment): Unit =
    locked.set(false)
    plan.update(p => Plan(p.l.map(r => if r.id == ride.id then ride else r)))

  /** One place earlier (-1) or later (1), with every ride after it retimed. */
  def move(id: Long, by: Int): Unit =
    locked.set(false)
    plan.update(TripPlanning.move(_, id, by, now))

  /** The same rides from now on. */
  def useNow(): Unit =
    TripPlanning.useNow(plan.now(), now) match
      case Left(message) => notice.set(Some(message))
      case Right(same) if same == plan.now() && date.now() == today() => notice.set(Some("This trip already uses the next departures."))
      case Right(updated) =>
        undo.set(Some((plan.now(), date.now())))
        date.set(today())
        plan.set(updated)
        locked.set(false)
        notice.set(Some("Upcoming departures selected. Stopovers kept."))

  def undoLast(): Unit = undo.now().foreach { (before, day) =>
    date.set(day)
    plan.set(before)
    undo.set(None)
    notice.set(None)
  }

  // --- saved trips -------------------------------------------------------------------------

  /** Whether it was saved. */
  def saveAs(name: String): Boolean =
    val made = SavedPlan.create(plan.now(), Some(name.trim.take(20)).filter(_.nonEmpty).getOrElse(Trip.suggestedName))
    val ok   = db.saveSavedPlan(made)
    if ok then { settle(made); hasSaved.set(true); locked.set(true) }
    ok

  /** Over the saved trip it came from, keeping its name unless there's a new one. */
  def saveChanges(name: String = ""): Boolean = saved.now().exists { s =>
    val updated = (if name.trim.isEmpty then s else s.withName(name.trim)).withPlan(plan.now())
    val ok      = db.saveSavedPlan(updated)
    if ok then settle(updated)
    ok
  }

  def discardChanges(): Unit = saved.now().flatMap(s => db.getSavedPlan(s.id)).foreach { fresh =>
    plan.set(fresh.plan)
    settle(fresh)
    locked.set(true)
  }

  private def settle(s: SavedPlan): Unit =
    saved.set(Some(s))
    original.set(Some(s.plan))

  /** A saved trip as it was saved. */
  def open(s: SavedPlan): Unit = show(s, s.plan)

  /** A saved trip from now on, or why it can't be. */
  def openNow(s: SavedPlan): Either[String, Unit] = TripPlanning.useNow(s.plan, now).map(show(s, _))

  private def show(s: SavedPlan, as: Plan): Unit =
    date.set(today())
    settle(s) // before the plan, so whatever watches both never pairs the new plan with the old trip
    plan.set(as)
    browsing.set(false)
    adding.set(false)
    locked.set(as == s.plan)

  def delete(s: SavedPlan): Unit =
    db.deleteSavedPlan(s.id)
    if saved.now().exists(_.id == s.id) then saved.set(None)
    hasSaved.set(db.hasSavedPlans)

  def startNew(): Unit =
    date.set(today())
    db.saveDailyPlanOnly(Plan(Seq.empty))
    plan.set(Plan(Seq.empty))
    saved.set(None)
    original.set(None)
    locked.set(false)
    adding.set(true)

object Trip:
  /** "Fri, Mar 15" */
  def suggestedName: String = Dates(Some("America/Denver")).day(scala.scalajs.js.Date.now())
