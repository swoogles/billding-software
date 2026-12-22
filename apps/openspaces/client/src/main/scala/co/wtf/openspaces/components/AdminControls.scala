package co.wtf.openspaces.components

import com.billding.platform.client.{Actions, Dialog, Text}
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.{*, given}

import co.wtf.openspaces.{AppState, RandomActionClient}

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.util.{Failure, Success}

/** What admins can do to the whole event. Clearing the schedule asks for a typed phrase first. */
object AdminControls:
  def apply(
    $showAdminControls: Signal[Boolean],
    client: RandomActionClient,
  ): HtmlElement =
    val version = Var("...")
    val outcome = Var("")

    /** A job on the server: its button waits while it runs, then the line below says how it went. */
    final class Job[A](name: String, start: () => Future[A], describe: A => String):
      val running = Var(false)
      def run(): Unit =
        running.set(true)
        start().onComplete { result =>
          running.set(false)
          outcome.set(result match
            case Success(a) => describe(a)
            case Failure(_) => s"$name failed."
          )
        }

    def jobButton(label: String, style: String, job: Job[?], onTap: () => Unit): HtmlElement =
      button(
        typ := "button", cls := s"button small $style",
        disabled <-- job.running,
        child.text <-- job.running.signal.map(if _ then "⏳" else label),
        onClick --> (_ => onTap()),
      )

    val schedule = Job("Scheduling", () => client.runScheduling, r =>
      s"Sched ${r.scheduled} • Move ${r.moved} • Unsched ${r.unscheduled} • Locked ${r.lockedExcluded}")
    val clear = Job("Clear schedule", () => client.clearSchedule, r => s"Cleared ${r.cleared} topics from schedule")
    val reload = Job("Reload from DB", () => client.reloadState, r =>
      s"Reloaded DB state: ${r.discussions} discussions • ${r.lightningTalks} lightning • ${r.hackathonProjects} hackathon • ${r.activities} activities")

    def confirmClear(): Unit =
      Dialog.confirm(
        "Clear the entire schedule?",
        yes = "Clear it",
        danger = true,
        message = "Topics won't be deleted, but they all lose their room and time.",
        typeFirst = "unschedule all",
      )(clear.run())

    div(
      cls := tw"px-4",
      display <-- $showAdminControls.map(if _ then "block" else "none"),
      onMountCallback(_ => client.version.onComplete(v => version.set(v.fold(_ => "?", _.version.take(7))))),
      Actions(
        jobButton("✨ Schedule Topics", "primary", schedule, () => schedule.run()),
        // The grid for placing and swapping topics by hand (ScheduleView)
        button(typ := "button", cls := "button small", "🗓 Arrange by hand", onClick --> (_ => AppState.navigateTo(AppView.Admin))),
        jobButton("🧹 Clear Schedule", "", clear, () => confirmClear()),
        jobButton("↻ Reload DB", "", reload, () => reload.run()),
        // Who gets in: central sign-in's admin page (grants, and who's asking)
        a(cls := "button small", href := "/auth/admin", "👥 Users"),
      ),
      Text.hint(child.text <-- version.signal.combineWith(outcome.signal).map((v, said) => List(s"v$v", said).filter(_.nonEmpty).mkString(" · "))),
    )
