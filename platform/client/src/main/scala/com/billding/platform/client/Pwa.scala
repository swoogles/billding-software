package com.billding.platform.client

import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom

import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.timers.*
import scala.util.Try

/** The browser half of `platform/pwa`'s WebApp: what every app's client calls. */
object Pwa:
  /** Lets the app open with no signal once installed. Skipped on localhost, where a saved copy
    * would only hide the change being worked on. A failure is logged; the app works without it.
    */
  def registerServiceWorker(): Unit =
    val sw = dom.window.navigator.asInstanceOf[js.Dynamic].serviceWorker
    if !js.isUndefined(sw) && !dom.window.location.hostname.endsWith("localhost") then
      sw.register("/sw.js").asInstanceOf[js.Promise[Any]].`then`[Unit](
        (_: Any) => (),
        (e: Any) => dom.console.warn(s"service worker: registration failed: $e"),
      )

  /** What every app's client starts with (WebApp's default, `Updates.WhenAsked`): registers the
    * service worker, learns whether the app is saved for offline use, and switches to each new
    * release by itself when the app is opened or brought back on screen, never mid-use. A
    * release that arrives while someone is using the app waits as "Update app" in the bar
    * (and is taken next time they come back); put `Offline.footer` under the page to say
    * whether it works offline.
    */
  object Offline:
    private val readyVar   = Var(false)
    private val problemVar = Var(Option.empty[String])
    private val updateVar  = Var(Option.empty[() => Unit])
    // What the page's "Update app" button was last told: false while a reload would lose work.
    private var canUpdateNow = true

    /** Every file the app needs is saved, so it opens with no signal. */
    val ready: Signal[Boolean] = readyVar.signal

    /** Why it isn't (yet) saved, in words for the person using it. */
    val problem: Signal[Option[String]] = problemVar.signal

    /** A new release is downloaded and waiting; calling this switches to it and reloads. */
    val update: Signal[Option[() => Unit]] = updateVar.signal

    /** Also, unless `signInOn401` is false: when one of the app's own requests gets a 401 (the
      * session ran out), the page goes through sign-in and back (see `signIn`).
      */
    def register(signInOn401: Boolean = true): Unit =
      watchReplies(signInOn401)
      Keyboard.track()
      val navigator = dom.window.navigator.asInstanceOf[js.Dynamic]
      if js.isUndefined(navigator.serviceWorker) then
        problemVar.set(Some("Offline use isn't available in this browser."))
      else if dom.window.location.hostname.endsWith("localhost") then
        // As registerServiceWorker: a saved copy would only hide the change being worked on.
        problemVar.set(Some("Not saved for offline use on localhost."))
      else start(navigator.serviceWorker)

    /** Wraps `fetch`, for every reply from this app's own server, whatever code made the request:
      *  - a 401 (with `signInOn401`) sends the page through sign-in. Not twice within a minute: if
      *    signing in didn't help, the page shows its own error instead.
      *  - any other failure asks whether a newer release is out (`checkForNewer`): an old page
      *    asking for something the server no longer has, or in a shape it no longer takes, then
      *    updates itself instead of showing the error.
      */
    private def watchReplies(signInOn401: Boolean): Unit =
      val window   = dom.window.asInstanceOf[js.Dynamic]
      val original = window.fetch
      val Key      = "pwa:signin-at"
      window.fetch = { (input: js.Any, init: js.UndefOr[js.Any]) =>
        val result = original.call(window, input, init).asInstanceOf[js.Promise[js.Dynamic]]
        result.`then`[js.Dynamic]({ (response: js.Dynamic) =>
          val url    = new dom.URL(response.url.asInstanceOf[String], dom.window.location.href)
          val status = response.status.asInstanceOf[Int]
          if url.origin == dom.window.location.origin && !response.ok.asInstanceOf[Boolean] then
            if status == 401 then
              val last = Try(Option(dom.window.sessionStorage.getItem(Key))).toOption.flatten.flatMap(_.toDoubleOption).getOrElse(0.0)
              val now  = js.Date.now()
              if signInOn401 && now - last > 60000 then
                Try(dom.window.sessionStorage.setItem(Key, now.toString))
                signIn()
            else if url.pathname != "/sw.js" then checkForNewer()
          response
        }: js.Function1[js.Dynamic, js.Dynamic | js.Thenable[js.Dynamic]])
      }: js.Function2[js.Any, js.UndefOr[js.Any], js.Promise[js.Dynamic]]

    private var checkedAt = 0.0

    /** For a request that failed: if a newer release than this page's is out (the browser checks
      * `/sw.js`, which is never cached), the failure was probably this page being out of date, so
      * it updates itself (`catchUp`). Nothing happens when this is the newest release. At most
      * every 30 seconds.
      */
    def checkForNewer(): Unit =
      val now = js.Date.now()
      if now - checkedAt >= 30000 then
        checkedAt = now
        registered.foreach { registration =>
          // On a first visit the worker being installed is this page's own release, not a newer one.
          def newer = present(registration.active) && (present(registration.waiting) || present(registration.installing))
          if newer then catchUp(): Unit
          else
            registration.update().asInstanceOf[js.Promise[Any]].`then`[Unit](
              (_: Any) => if newer then catchUp(): Unit,
              (_: Any) => (),
            ): Unit
        }

    private def present(x: js.Dynamic): Boolean = x != null && !js.isUndefined(x)

    // Set when this page asked for the update, so the new worker taking over reloads it.
    private var applying   = false
    private var registered = Option.empty[js.Dynamic]
    private val CatchUpKey = "pwa:catch-up-at"

    /** For a reply this page's code can't read: almost always the page is an older release than
      * the server. Switches to the newest release (fetching it first if it isn't here yet) and
      * reloads, saying so on screen. Only once in five minutes, so a reply that's odd for some
      * other reason can't reload the page over and over, and never while the page's `canUpdate`
      * says a reload would lose work: false then, and the page shows its error.
      */
    def catchUp(): Boolean =
      val now  = js.Date.now()
      val last = Try(Option(dom.window.sessionStorage.getItem(CatchUpKey))).toOption.flatten.flatMap(_.toDoubleOption).getOrElse(0.0)
      // Not while the page says a reload would lose work (an unsent draft): its error shows instead.
      if now - last < 5 * 60000 || !canUpdateNow then false
      else
        Try(dom.window.sessionStorage.setItem(CatchUpKey, now.toString))
        dom.console.warn("pwa: a reply this release can't read; updating the app and reloading")
        showCatchingUp()
        def reload(): Unit = dom.window.location.reload()
        registered match
          case None => reload()
          case Some(registration) =>
            applying = true
            def activate(): Boolean =
              val waiting = registration.waiting
              if present(waiting) then { waiting.postMessage("ACTIVATE_UPDATE"); true } else false
            if !activate() then
              registration.update().asInstanceOf[js.Promise[Any]].`then`[Unit](
                (_: Any) =>
                  if !activate() then
                    val installing = registration.installing
                    if present(installing) then
                      installing.addEventListener("statechange", { (_: dom.Event) =>
                        if installing.state.asInstanceOf[String] == "installed" then activate(): Unit
                      }: js.Function1[dom.Event, Unit])
                    else reload() // no newer release: a plain reload is all there is to do
                ,
                (_: Any) => reload(),
              )
            // However that goes, the page reloads: the new release taking over does it sooner.
            setTimeout(10000)(reload()): Unit
        true

    private def showCatchingUp(): Unit =
      val note = dom.document.createElement("div")
      note.setAttribute("class", "pwa-catching-up")
      note.setAttribute("role", "status")
      note.textContent = "Updating to the latest version of the app…"
      dom.document.body.appendChild(note): Unit

    /** Nobody's in the middle of something: the page allows it (`canUpdate`) and no text field has
      * the cursor in it.
      */
    private def quiet: Boolean =
      val active = dom.document.activeElement
      val typing = active != null && (active.tagName match
        case "TEXTAREA" => true
        case "INPUT"    => !Set("button", "checkbox", "radio", "range", "submit", "reset", "file", "color")
          .contains(active.getAttribute("type") match { case null => "text"; case t => t.toLowerCase })
        case _          => active.getAttribute("contenteditable") == "true")
      canUpdateNow && !typing

    private def start(workers: js.Dynamic): Unit =
      // The app was just opened or brought back on screen (hidden at least this long), and hasn't
      // been touched since: the moment to switch to a waiting release without interrupting anyone.
      val AwayMs   = 30000.0
      val WindowMs = 15000.0
      var backAt    = js.Date.now()
      var hiddenAt  = Option.empty[Double]
      var touchedAt = 0.0
      def touched(): Unit = touchedAt = js.Date.now()
      dom.document.addEventListener("pointerdown", (_: dom.Event) => touched(), true)
      dom.document.addEventListener("keydown", (_: dom.Event) => touched(), true)
      def justBack: Boolean = touchedAt < backAt && js.Date.now() - backAt < WindowMs

      def checkReady(): Unit =
        val controller = workers.controller
        if present(controller) then
          val channel = new dom.MessageChannel()
          val timeout = setTimeout(10000) {
            channel.port1.close()
            if !readyVar.now() then problemVar.set(Some("Offline download not confirmed. Reopen while connected to finish."))
          }
          channel.port1.onmessage = (event: dom.MessageEvent) =>
            clearTimeout(timeout)
            val ready = event.data.asInstanceOf[js.Dynamic].ready.asInstanceOf[Boolean]
            readyVar.set(ready)
            problemVar.set(Option.unless(ready)("Offline download incomplete. Reconnect and reopen the app."))
            channel.port1.close()
          controller.postMessage("OFFLINE_STATUS", js.Array(channel.port2))

      workers.oncontrollerchange = { (_: dom.Event) =>
        updateVar.set(None)
        if applying then dom.window.location.reload() else checkReady()
      }: js.Function1[dom.Event, Unit]

      workers.register("/sw.js", js.Dynamic.literal(scope = "/", updateViaCache = "none"))
        .asInstanceOf[js.Promise[js.Dynamic]]
        .`then`[Unit](
          { (registration: js.Dynamic) =>
            registered = Some(registration)
            def offerUpdate(): Unit =
              val waiting = registration.waiting
              // Only an update: the first install takes over by itself.
              if present(waiting) && present(workers.controller) then
                val activate: () => Unit = () => { applying = true; waiting.postMessage("ACTIVATE_UPDATE"): Unit }
                updateVar.set(Some(activate))
                if justBack && quiet then activate()

            // Back on screen after a while: take a release that's waiting, and look for a newer one.
            dom.document.addEventListener("visibilitychange", { (_: dom.Event) =>
              val now = js.Date.now()
              if dom.document.visibilityState == dom.VisibilityState.hidden then hiddenAt = Some(now)
              else
                if hiddenAt.exists(now - _ >= AwayMs) then
                  backAt = now
                  offerUpdate()
                  registration.update().asInstanceOf[js.Promise[Any]].`then`[Unit]((_: Any) => (), (_: Any) => ()): Unit
                hiddenAt = None
            }: js.Function1[dom.Event, Unit])

            def watchInstall(): Unit =
              val installing = registration.installing
              if present(installing) then
                installing.onstatechange = { (_: dom.Event) =>
                  installing.state.asInstanceOf[String] match
                    case "installed" => offerUpdate(); checkReady()
                    case "redundant" if !readyVar.now() =>
                      problemVar.set(Some("Offline download failed. Reconnect and reopen the app to retry."))
                    case _ => ()
                }: js.Function1[dom.Event, Unit]

            registration.onupdatefound = { (_: dom.Event) => watchInstall() }: js.Function1[dom.Event, Unit]
            offerUpdate()
            watchInstall()
            checkReady()
            workers.ready.asInstanceOf[js.Promise[js.Any]].`then`[Unit]((_: js.Any) => checkReady())
            ()
          }: js.Function1[js.Dynamic, Unit],
          // Failures are shown, a blocked or private window included; the app works without it.
          { (e: Any) =>
            dom.console.warn(s"service worker: registration failed: $e")
            problemVar.set(Some("Offline use unavailable. Reopen while connected to try again."))
          }: js.Function1[Any, Unit],
        )

    /** A line saying whether the app works offline, with "Update app" when a release is waiting.
      * `canUpdate` holds the button back, e.g. while unsaved work would be lost by the reload.
      */
    def status(canUpdate: Signal[Boolean] = Val(true)): HtmlElement =
      readiness.amend(updateButton(canUpdate))

    /** The page's footer: whether the app works offline ("Update app" is in the bar). */
    def footer: HtmlElement = footerTag(cls := "page-foot", readiness)

    /** The same line without "Update app", for a page whose app bar already offers it. */
    def readiness: HtmlElement =
      val online = Var(dom.window.navigator.onLine)
      div(
        cls  := "offline-status",
        role := "status",
        windowEvents(_.onOnline) --> (_ => online.set(true)),
        windowEvents(_.onOffline) --> (_ => online.set(false)),
        span(child.text <-- ready.combineWith(problem, online.signal).map {
          case (true, _, true)            => "Available offline"
          case (true, _, false)           => "Offline · using the saved copy"
          case (false, Some(message), _)  => message
          case (false, None, false)       => "Not saved for offline use yet. Connect once to download the app."
          case (false, None, true)        => "Saving for offline use…"
        }),
      )

    /** Just "Update app", only while a new release is waiting: for an app that needn't say it
      * works offline. `canUpdate` as for `status`.
      */
    def updateButton(canUpdate: Signal[Boolean] = Val(true)): Modifier[HtmlElement] =
      Seq(
        canUpdate --> (ok => canUpdateNow = ok),
        child.maybe <-- update.map(_.map { activate =>
          button(cls := "update-app", "Update app", disabled <-- canUpdate.map(!_), onClick --> (_ => activate()))
        }))

  /** Back through sign-in to where the person is now, for a page that got a 401 from its own
    * API (the session ran out). A page the service worker served never reaches the server's own
    * redirect to sign-in, so it has to go itself. Only for apps behind sign-in.
    */
  def signIn(): Unit =
    val here = dom.window.location
    val back = js.URIUtils.encodeURIComponent(here.pathname + here.search + here.hash)
    dom.window.location.assign(s"/auth/signin?return=$back")

  /** Notifications the app shows, through its service worker, so they also work on Android
    * (which allows no others) and in the installed app on iOS. Tapping one brings the app back,
    * at its `url` if it has one. Showing is up to the page: a reminder that must arrive while
    * the app is closed needs a push from the server, which this doesn't do.
    */
  object Notifications:
    private def notification: js.Dynamic = dom.window.asInstanceOf[js.Dynamic].Notification

    /** This browser can show them (iOS only in the app installed on the Home Screen). */
    def supported: Boolean =
      !js.isUndefined(notification) && !js.isUndefined(dom.window.navigator.asInstanceOf[js.Dynamic].serviceWorker)

    /** "granted", "denied" or "default" (not asked yet). */
    def permission: String = if supported then notification.permission.asInstanceOf[String] else "denied"

    /** Asks the person, once; true if the app may show notifications. Call it from a tap. */
    def allow(): Future[Boolean] =
      if !supported then Future.successful(false)
      else if permission != "default" then Future.successful(permission == "granted")
      else notification.requestPermission().asInstanceOf[js.Promise[String]].toFuture.map(_ == "granted")

    /** Shows one now. One with the same `tag` replaces it (it alerts again with `renotify`).
      * `icon` is the app's own unless given.
      */
    def show(
      title: String,
      body: String,
      tag: String = "",
      url: String = "",
      renotify: Boolean = true,
      icon: String = "/icons/icon-192.png",
    ): Future[Unit] =
      val options = js.Dynamic.literal(body = body, icon = icon, data = js.Dynamic.literal(url = url))
      if tag.nonEmpty then
        options.tag = tag
        options.renotify = renotify
      registration.flatMap {
        case Some(reg) => reg.showNotification(title, options).asInstanceOf[js.Promise[Any]].toFuture.map(_ => ())
        // No worker (e.g. on localhost): the page's own, where the browser allows one.
        case None => Future(js.Dynamic.newInstance(notification)(title, options)).map(_ => ())
      }

    /** Takes away the ones showing with this tag. */
    def close(tag: String): Future[Unit] =
      registration.flatMap {
        case Some(reg) =>
          reg.getNotifications(js.Dynamic.literal(tag = tag)).asInstanceOf[js.Promise[js.Array[js.Dynamic]]]
            .toFuture.map(_.foreach(_.close()))
        case None => Future.unit
      }

    private def registration: Future[Option[js.Dynamic]] =
      if !supported then Future.failed(Exception("Notifications aren't available in this browser."))
      else
        dom.window.navigator.asInstanceOf[js.Dynamic].serviceWorker.getRegistration()
          .asInstanceOf[js.Promise[js.UndefOr[js.Dynamic]]].toFuture.map(_.toOption)

  /** The number on the app's Home Screen icon (0 takes it away): installed apps on Android,
    * desktop Chrome/Edge, and iOS 16.4+ once the person has allowed notifications. Does nothing
    * where the browser has no badge, and never fails the page.
    */
  def badge(count: Int): Unit =
    val navigator = dom.window.navigator.asInstanceOf[js.Dynamic]
    if !js.isUndefined(navigator.setAppBadge) then
      Try(if count > 0 then navigator.setAppBadge(count) else navigator.clearAppBadge()).foreach { p =>
        // Refused (not installed, no permission): nothing to show, nothing to say.
        if !js.isUndefined(p) && p != null then p.asInstanceOf[js.Promise[Any]].`then`[Unit]((_: Any) => (), (_: Any) => ())
      }

  /** Keeps what's fixed along the bottom (an add bar, Undo) above the on-screen keyboard: sets
    * `--keyboard-inset` on `<html>` to how much of the window the keyboard covers (0px when it's
    * down) and `data-keyboard` while it's up, so the page can drop the home-indicator gap. iOS and
    * Android's default leave fixed elements under the keyboard otherwise. `Offline.register`
    * starts it; platform.css uses it for Undo and Ask.
    */
  object Keyboard:
    private var started = false

    def track(): Unit =
      val viewport = dom.window.asInstanceOf[js.Dynamic].visualViewport
      if !started && !js.isUndefined(viewport) && viewport != null then
        started = true
        val root = dom.document.documentElement.asInstanceOf[dom.html.Element]
        def update(): Unit =
          val scale = viewport.scale.asInstanceOf[Double]
          // Pinch-zoomed: the visual viewport is small because of the zoom, not a keyboard.
          val covered =
            if scale > 1.01 then 0.0
            else math.max(0.0, dom.window.innerHeight - viewport.height.asInstanceOf[Double] - viewport.offsetTop.asInstanceOf[Double])
          root.style.setProperty("--keyboard-inset", s"${math.round(covered)}px")
          // Browser bars coming and going move it a little; a keyboard is far taller.
          if covered > 120 then root.setAttribute("data-keyboard", "") else root.removeAttribute("data-keyboard")
        viewport.addEventListener("resize", (_: dom.Event) => update())
        viewport.addEventListener("scroll", (_: dom.Event) => update())
        update()

  /** Opened from the Home Screen, so with no browser bars and no back button. */
  def installed: Boolean =
    dom.window.matchMedia("(display-mode: standalone)").matches ||
      dom.window.navigator.asInstanceOf[js.Dynamic].standalone.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false)

/** The host redirects `/auth/apps` to the launcher on the base domain, including for public apps.
  */
object AllApps:
  val Path = "/auth/apps"

  def link(mods: Modifier[HtmlElement]*): HtmlElement =
    a(href := Path, cls := "bar-icon all-apps", aria.label := "All apps", title := "All apps",
      img(src := "/all-apps.svg", widthAttr := 28, heightAttr := 28, alt := ""), mods)
