package com.billding.platform.testkit

import com.billding.platform.hosting.SignedInUser
import com.microsoft.playwright.{Browser, BrowserContext, Page, Playwright}

import java.nio.file.{Files, Paths}
import scala.jdk.CollectionConverters.*
import zio.{Scope, ZIO, ZLayer}

/** Playwright's Chromium for an app's browser tests (the e2e project adds Playwright itself:
  * `Apps.e2e` in the build).
  */
object Chromium:
  /** A fresh headless Chromium for `body`, closed after, with the test's result read while it's
    * still open (see [[settled]]).
    */
  def use[A](body: Browser => A): A =
    val pw = Playwright.create()
    try settled(body(pw.chromium().launch())) finally pw.close()

  /** Chromium for a whole suite, as a layer: headless unless `HEADLESS=false`, which also slows
    * each step down so you can watch.
    */
  val layer: ZLayer[Any, Throwable, Browser] =
    ZLayer.scoped:
      val headless = !sys.env.get("HEADLESS").contains("false")
      for
        pw      <- ZIO.acquireRelease(ZIO.attemptBlocking(Playwright.create()))(pw => ZIO.attemptBlocking(pw.close()).orDie)
        browser <- ZIO.acquireRelease(ZIO.attemptBlocking(
                     pw.chromium().launch(com.microsoft.playwright.BrowserType.LaunchOptions().setHeadless(headless).setSlowMo(if headless then 0 else 100))
                   ))(b => ZIO.attemptBlocking(b.close()).orDie)
      yield browser

  /** zio-test's `assertTrue` checks its expressions only when the result is read, which would be
    * after the browser has closed; this reads it now.
    */
  def settled[A](result: A): A =
    result match
      case r: zio.test.TestResult => r.isSuccess
      case _                      => ()
    result

  /** A phone-sized window, signed in as `email` the way the gate forwards it (or signed out). */
  def phone(browser: Browser, email: Option[String] = None, admin: Boolean = false): BrowserContext =
    val headers = email.map(SignedInUser.HeaderName -> _).toMap ++ Option.when(admin)(SignedInUser.AdminHeader -> "true")
    val context = browser.newContext(new Browser.NewContextOptions().setViewportSize(390, 844).setExtraHTTPHeaders(headers.asJava))
    // Chromium doesn't send extra headers on a WebSocket's handshake, so live updates would be
    // refused as signed out: the same claims go in a cookie, which LocalServer turns back into them.
    val cookies = headers.toList.map((name, value) =>
      new com.microsoft.playwright.options.Cookie(LocalServer.ClaimCookie + name, java.net.URLEncoder.encode(value, "UTF-8")).setDomain("127.0.0.1").setPath("/")
    )
    if cookies.nonEmpty then context.addCookies(cookies.asJava)
    context

  /** Counts the page's `Burst.at` celebrations from its next load on; read with [[bursts]],
    * and the sounds they really start (`Pop`), read with [[pops]].
    */
  def countBursts(page: Page): Unit =
    page.addInitScript(
      "window.__bursts = 0; new MutationObserver(ms => ms.forEach(m => m.addedNodes.forEach(n => {" +
        " if (n.classList && n.classList.contains('burst-dots--page')) window.__bursts++ })))" +
        ".observe(document, { childList: true, subtree: true });" +
        " window.__pops = 0; const start = OscillatorNode.prototype.start; OscillatorNode.prototype.start = function(...a) {" +
        " if (this.context.state === 'running') window.__pops++; return start.apply(this, a) }"
    ): Unit

  def bursts(page: Page): Int = page.evaluate("window.__bursts").toString.toInt

  /** Lets a test make the page's connections go dead, from its next load on. After `sever`, the
    * WebSockets it has stay "open" but nothing arrives on them, and closing one takes seconds, as on
    * a phone that lost its signal; new ones work unless `blocked`.
    */
  def severable(page: Page): Unit =
    page.addInitScript(
      "(() => { const Real = WebSocket; const all = []; window.__made = () => all.length; window.__sever = () => all.forEach(ws => ws.dead = true);" +
        " window.WebSocket = class extends Real { constructor(url, ...a) { super(window.__blocked ? 'ws://127.0.0.1:1/' : url, ...a); all.push(this);" +
        " this.addEventListener('message', e => { if (this.dead) e.stopImmediatePropagation() }) }" +
        " close(...a) { if (this.dead) setTimeout(() => super.close(...a), 4000); else super.close(...a) } } })()"
    )

  def sever(page: Page, blocked: Boolean = false): Unit = page.evaluate(s"window.__blocked = $blocked; window.__sever()"): Unit

  /** How many WebSockets a [[severable]] page has made. */
  def sockets(page: Page): Int = page.evaluate("window.__made()").toString.toInt

  def unblock(page: Page): Unit = page.evaluate("window.__blocked = false"): Unit

  def pops(page: Page): Int = page.evaluate("window.__pops").toString.toInt

  /** Drags `el` sideways by `share` of its width (negative for left) and lets go. */
  def swipe(page: Page, el: com.microsoft.playwright.Locator, share: Double): Unit =
    val box = el.boundingBox()
    val y   = box.y + box.height / 2
    val x0  = box.x + box.width / 2
    page.mouse().move(x0, y)
    page.mouse().down()
    (1 to 10).foreach(i => page.mouse().move(x0 + share * box.width * i / 10, y))
    page.mouse().up()

  /** A screenshot in the e2e project's `screenshots/`. */
  def shot(page: Page, name: String, fullPage: Boolean = true): Unit =
    val dir = Paths.get("screenshots")
    Files.createDirectories(dir)
    page.screenshot(new Page.ScreenshotOptions().setPath(dir.resolve(name)).setFullPage(fullPage))
