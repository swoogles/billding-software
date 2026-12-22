package crestedbutte.laminar

import com.billding.platform.client.{Alert, AppBar, Every, Pwa}
import com.billding.time.WallTime
import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.*
import crestedbutte.pwa.Persistence

import java.time.{Clock, LocalDate, LocalTime}
import java.time.format.DateTimeFormatter

object FullApp:
  private val HourMinute = DateTimeFormatter.ofPattern("HH:mm")

  /** `clock` is fixed for a page opened with `?time=`. */
  def apply(clock: Clock): HtmlElement =
    val db  = Persistence()
    def time = WallTime(LocalTime.now(clock).format(HourMinute))
    val now = Var(time)
    div(
      Every.mounted(10 * 1000)(now.set(time)),
      AppBar.public("CB Buses", canUpdate = db.storageProblem.signal.map(_.isEmpty))(),
      div(cls := tw"flex justify-center pt-2 text-sm text-(--muted)", Pwa.Offline.readiness),
      BusLocation.indicator,
      child.maybe <-- db.storageProblem.signal.map(_.map(Alert.bad(_))),
      mainTag(idAttr := "container", TripView(now.signal, db, () => LocalDate.now(clock).toString)),
    )
