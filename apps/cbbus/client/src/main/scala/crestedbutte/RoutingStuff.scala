package crestedbutte

import com.billding.time.WallTime
import crestedbutte.laminar.{AppMode, Components}
import crestedbutte.url_routing.BusPage
import urldsl.errors.DummyError
import urldsl.language.QueryParameters

import java.time.OffsetDateTime

object RoutingStuff {
  import com.raquo.laminar.api.L
  import com.raquo.laminar.api.L.*
  import com.raquo.waypoint.*
  import zio.json.*

  val params: QueryParameters[
    (Option[String], Option[String], Option[String], Option[String]),
    DummyError,
  ] =
    param[
      String,
    ]("mode").? & param[String]("time").? & param[String]("plan").? & param[String]("add").?

  private val prodRoute =
    Route.onlyQuery[BusPage,
                    (
                      Option[String],
                      Option[String],
                      Option[String],
                      Option[String],
                    ),
    ](
      encode = BusPage.encodePage,
      decode = BusPage.decodePage,
      pattern = root ? params,
    )

  private val router = new Router[BusPage](
    routes = List(
      prodRoute,
    ),
    getPageTitle = _ => "CB Buses",
    serializePage = _.toJson, // for the History API's log
    deserializePage = pageStr =>
      pageStr.fromJson[BusPage].fold(e => throw new IllegalArgumentException(s"Unreadable page in history: $e"), identity),
    routeFallback = _ =>
      BusPage(
        mode = AppMode.Production,
        fixedTime = None,
        plan = None,
      ),
  )

  private val splitter =
    SplitRender[BusPage, HtmlElement](router.currentPageSignal)
      .collectSignal[BusPage]($loginPage =>
        div(
          child <-- $loginPage.map(busPageInfo =>
            Components.FullApp(
              busPageInfo.javaClock,
            ),
          ),
        ),
      )

  val app: Div = div(
    child <-- splitter.signal,
  )

}
