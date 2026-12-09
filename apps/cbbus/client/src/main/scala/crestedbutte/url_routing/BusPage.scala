package crestedbutte.url_routing

import com.billding.time.WallTime
import crestedbutte.laminar.{AppMode, Components}
import urldsl.errors.DummyError
import urldsl.language.QueryParameters
import java.time.ZoneId

import java.time.OffsetDateTime

import zio.json.*
import crestedbutte.Plan
import com.raquo.laminar.api.L
import com.raquo.laminar.api.L.*
import com.raquo.waypoint.*
import crestedbutte.UrlEncoding
import crestedbutte.pwa.Persistence

case class BusPage(
  mode: AppMode,
  fixedTime: Option[WallTime],
  plan: Option[Plan]) derives JsonCodec {

  val javaClock =
    if (fixedTime.isDefined)
      java.time.Clock.fixed(
        OffsetDateTime
          .parse(
            s"2025-02-21T${fixedTime.get.toEUString}:00.00-07:00",
          )
          .toInstant,
        ZoneId.of("America/Denver"),
      )
    else
      java.time.Clock.system(ZoneId.of("America/Denver"))
}

object BusPage {
  val encodePage: BusPage => (
    Option[String],
    Option[String],
    Option[String],
  ) =
    page =>
      (Some(page.mode.toString),
       page.fixedTime.map(_.toEUString),
       page.plan.map(UrlEncoding.encode),
      )

  val decodePage = {
    (
      mode: Option[String],
      time: Option[String],
      plan: Option[String],
    ) =>
      BusPage(
        mode =
          mode.map(AppMode.valueOf).getOrElse(AppMode.Production),
        fixedTime = time.map(WallTime.apply),
        plan = plan.flatMap { planUrl =>
          val res = UrlEncoding.decodePlan(planUrl).toOption
          try
            val db = Persistence()
            res.foreach { imported =>
              val date = if (time.isDefined) "2025-02-21" else
                java.time.LocalDate.now(ZoneId.of("America/Denver")).toString
              db.importSharedPlan(imported, date)
            }
            db.setScheduleLocked(true) // Lock when loading from URL
          catch {
            case ex => println("Probably not running in a browser")
          }
          res
        },
      )
  }.tupled

}
