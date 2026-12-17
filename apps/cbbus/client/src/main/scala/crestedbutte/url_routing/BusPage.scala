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
    Option[String],
  ) =
    page =>
      (Some(page.mode.toString),
       page.fixedTime.map(_.toEUString),
       page.plan.map(UrlEncoding.encode),
       None,
      )

  val decodePage = {
    (
      mode: Option[String],
      time: Option[String],
      plan: Option[String],
      add: Option[String],
    ) =>
      BusPage(
        mode =
          mode.map(AppMode.valueOf).getOrElse(AppMode.Production),
        fixedTime = time.map(WallTime.apply),
        plan = plan.flatMap { planUrl =>
          val res = UrlEncoding.decodePlan(planUrl).toOption
          try
            val db = Persistence()
            val date = if (time.isDefined) "2025-02-21" else
              java.time.LocalDate.now(ZoneId.of("America/Denver")).toString
            // add=1 (from an AI assistant's "Save to CB Buses"): keep today's plan and add the trip.
            val result = res.map { imported =>
              if (add.contains("1")) db.addSharedPlan(imported, date)
              else { db.importSharedPlan(imported, date); imported }
            }
            db.setScheduleLocked(true) // Lock when loading from URL
            result
          catch {
            case ex =>
              println("Probably not running in a browser")
              res
          }
        },
      )
  }.tupled

}
