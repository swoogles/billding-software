package crestedbutte.laminar

import com.jamesward.tailwind4s.tw
import com.raquo.laminar.api.L.*
import crestedbutte.{Location, GpsCoordinates, RtaStops}
import org.scalajs.dom
import scala.concurrent.{Future, Promise}
import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.util.{Failure, Success}
import zio.json.*

/** Only the signed-in launcher can opt this browser in. Recheck before every GPS request.
  * The bus app receives no account identity or location from the server.
  */
object BusLocation:
  private val root = dom.window.location.origin.replace("://bus.", "://")
  val settings = root + "/auth/location"
  val nearest = Var(Option.empty[(Location, Double, Double, Double)])
  private val status = Var("")

  private def request(path: String, data: Option[String] = None) =
    val init = new dom.RequestInit {}
    init.credentials = dom.RequestCredentials.include
    init.redirect = dom.RequestRedirect.error
    data.foreach { value =>
      init.method = dom.HttpMethod.POST
      init.body = value
    }
    dom.fetch(root + "/api/location/" + path, init).toFuture

  private def locate(): Future[com.billding.platform.client.Geolocation.Fix] =
    com.billding.platform.client.Geolocation.here()

  def start(): Unit =
    var busy = false
    var next = 0.0
    def tick(): Unit =
      if !busy && !dom.document.hidden && js.Date.now() >= next then
        busy = true
        next = js.Date.now() + 120000
        val update = for
          check <- request("device")
          if check.ok && !dom.document.hidden
          json <- check.text().toFuture
          version <- com.billding.platform.client.Http.read[Map[String, String]](json).toOption.flatMap(_.get("version")) match
            case Some(key) => Future.successful(key)
            case None => Future.failed(new Exception("Missing device version"))
          _ = status.set("Updating location • Manage")
          fix <- locate()
          if !dom.document.hidden
          point = js.Dynamic.literal(latitude = fix.latitude, longitude = fix.longitude,
            accuracy = fix.accuracy, captured = math.floor(fix.at / 1000), version = version)
          saved <- request("refresh", Some(js.JSON.stringify(point)))
          if saved.ok
        yield fix
        update.onComplete { result =>
          busy = false
          result match
            case Success(fix) =>
              status.set("Sharing location • Manage")
              val (stop, km) = RtaStops.nearest(GpsCoordinates(fix.latitude, fix.longitude))
              nearest.set(Some((stop, km, fix.accuracy, fix.at)))
            case Failure(_) =>
              nearest.set(None)
              if status.now().nonEmpty then status.set("Location updates paused • Check settings")
        }
    if dom.window.location.hostname.startsWith("bus.") then
      dom.document.addEventListener("visibilitychange", (_: dom.Event) => tick())
      dom.window.setInterval(() => tick(), 5000)
      tick()

  def indicator: HtmlElement =
    div(child <-- status.signal.map { s =>
      if s.isEmpty then emptyNode else a(href := settings, cls := tw"block pt-2 text-center text-sm", s)
    })
