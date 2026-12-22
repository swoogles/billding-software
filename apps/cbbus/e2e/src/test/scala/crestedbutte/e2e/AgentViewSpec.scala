package crestedbutte.e2e

import com.billding.cbbus.CbBusApp
import crestedbutte.{Location, Plan, RTA, UrlEncoding}
import zio.json.*
import zio.test.*
import E2ESupport.*

/** `next_bus`'s view, sandboxed in a page that does what Claude or ChatGPT do around one. */
object AgentViewSpec extends ZIOSpecDefault:
  private def host(view: String, content: Map[String, String]): String =
    s"""<!doctype html><html><body>
       |<iframe id="view" sandbox="allow-scripts" style="width:390px;height:300px;border:0"></iframe>
       |<script>
       |  window.said = []; window.opened = "";
       |  const frame = document.getElementById('view');
       |  const send = m => frame.contentWindow.postMessage({ jsonrpc: '2.0', ...m }, '*');
       |  window.addEventListener('message', ({ source, data: m }) => {
       |    if (source !== frame.contentWindow || !m.method) return;
       |    window.said.push(m.method);
       |    if (m.method === 'ui/initialize') send({ id: m.id, result: {} });
       |    if (m.method === 'ui/notifications/initialized')
       |      send({ method: 'ui/notifications/tool-result', params: { structuredContent: ${content.toJson} } });
       |    if (m.method === 'ui/open-link') window.opened = m.params.url;
       |  });
       |  frame.srcdoc = ${view.toJson.replace("</", "<\\/")};
       |</script></body></html>""".stripMargin

  def spec = suite("The next_bus view")(
    test("shakes hands, shows the trip, reports its size, and asks the host to open Save to CB Buses") {
      withApp { (page, url) =>
        val segment = List(RTA.Northbound.fullSchedule, RTA.Southbound.fullSchedule)
          .flatMap(_.routeWithTimes.legs.flatMap(_.segmentFrom(Location.RecCenter, Location.MountaineerSquare))).head
        val plan = UrlEncoding.encode(Plan(List(segment)))
        val html = CbBusApp.agentViews.find(_.name == "next-bus").get.html(url)
        page.setDefaultTimeout(10000)
        page.setContent(host(html, Map("plan" -> plan)))
        val view = page.frameLocator("#view")
        view.getByText("Save to CB Buses").click()
        page.waitForFunction("window.opened !== '' && window.said.includes('ui/notifications/size-changed')")
        val said   = page.evaluate("window.said.slice(0, 2).join()").toString
        val opened = page.evaluate("window.opened").toString
        val shown  = view.locator(".AgentView").innerText()
        assertTrue(
          said == "ui/initialize,ui/notifications/initialized",
          opened == s"$url/?plan=${plan}&add=1",
          shown.contains("Mountaineer"),
        )
      }
    },
  )
