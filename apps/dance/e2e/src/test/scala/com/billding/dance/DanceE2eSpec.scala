package com.billding.dance

import com.billding.platform.testkit.Calls.call
import com.billding.platform.testkit.{Chromium, LocalServer, TestDatabase}
import com.microsoft.playwright.Page
import zio.*
import zio.http.Method
import zio.json.*
import zio.test.*

import java.util.concurrent.atomic.AtomicInteger

/** The music player on a phone, through the real server: the song is kept on the phone, and cues save. */
object DanceE2eSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  /** Two seconds of silence: a WAV the browser can play. */
  private def wav: Array[Byte] =
    val data = 16000
    val b    = java.nio.ByteBuffer.allocate(44 + data).order(java.nio.ByteOrder.LITTLE_ENDIAN)
    b.put("RIFF".getBytes).putInt(36 + data).put("WAVEfmt ".getBytes).putInt(16).putShort(1).putShort(1)
      .putInt(8000).putInt(8000).putShort(1).putShort(8).put("data".getBytes).putInt(data).put(Array.fill[Byte](data)(128.toByte))
    b.array

  /** Songs this page asked the server for. */
  private def fetches(page: Page): AtomicInteger =
    val n = AtomicInteger(0)
    page.onRequest(r => if r.url.endsWith("/song") && r.method == "GET" then n.incrementAndGet(): Unit)
    n

  def spec = suite("Dance on a phone")(
    test("the song downloads once, then comes from the phone; a new cue saves") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(DanceApp.Schema)
          routes <- Api.routes(ds)
          base   <- LocalServer.serve(routes)
          seen   <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val context = Chromium.phone(browser, Some("bill@example.com"), admin = true)
              context.request().put(s"$base/api/music/${Butte.Disco}/song", com.microsoft.playwright.options.RequestOptions.create()
                .setHeader("X-File-Name", "disco.wav").setHeader("Content-Type", "audio/wav").setData(wav))
              val page = context.newPage()
              page.setDefaultTimeout(8000)
              val asked = fetches(page)
              page.navigate(s"$base/?piece=${Butte.Disco}#music")
              page.locator(".music-play").waitFor()
              Chromium.shot(page, "practice.png")
              page.waitForTimeout(300)
              val first = asked.get
              page.reload()
              page.locator(".music-play").waitFor()
              page.locator(".music-head").getByText("Edit cues").click()
              page.waitForResponse(r => r.url.endsWith(s"/api/music/${Butte.Disco}") && r.request.method == "PUT",
                () => page.locator(".cue-mark").click())
              (first, asked.get)
            }
          }
          sheet  <- call(routes, Method.GET, s"/api/music/${Butte.Disco}", Some("bill@example.com"))
        yield assertTrue(seen == (1, 1), sheet._2.contains("\"Cue "))
      }
    } @@ withDb,
    test("songs phones kept before KeptFiles are still found") {
      ZIO.scoped {
        for
          ds     <- TestDatabase.pool(DanceApp.Schema)
          routes <- Api.routes(ds)
          base   <- LocalServer.serve(routes)
          seen   <- ZIO.attemptBlocking {
            Chromium.use { browser =>
              val page = Chromium.phone(browser, Some("ana@example.com")).newPage()
              page.setDefaultTimeout(8000)
              val asked = fetches(page)
              page.navigate(base)
              page.evaluate(
                """async (piece) => {
                  |  const db = await new Promise((ok, no) => {
                  |    const open = indexedDB.open("dance-music", 1);
                  |    open.onupgradeneeded = () => open.result.createObjectStore("songs");
                  |    open.onsuccess = () => ok(open.result); open.onerror = () => no(open.error);
                  |  });
                  |  await new Promise((ok, no) => {
                  |    const put = db.transaction("songs", "readwrite").objectStore("songs")
                  |      .put({ version: "v1", blob: new Blob(["song"], { type: "audio/mpeg" }) }, piece);
                  |    put.onsuccess = ok; put.onerror = () => no(put.error);
                  |  });
                  |  db.close();
                  |}""".stripMargin, Butte.Disco)
              page.navigate(s"$base/?piece=${Butte.Disco}#music")
              page.reload()
              page.locator(".music-play").waitFor()
              asked.get
            }
          }
        yield assertTrue(seen == 0)
      }
    } @@ withDb,
  ) @@ TestAspect.withLiveClock @@ TestAspect.sequential
