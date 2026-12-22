package co.wtf.openspaces.components

import com.raquo.laminar.api.L.{*, given}
import neotype.unwrap
import org.scalajs.dom
import co.wtf.openspaces.{AppState, ConnectionState, Person}
import co.wtf.openspaces.ConnectionStatusIndicator
import co.wtf.openspaces.services.GeolocationService
import co.wtf.openspaces.location.LocationAction
import com.jamesward.tailwind4s.tw

object NameBadge:
  def apply(
    name: Var[Person],
    connectionState: Signal[ConnectionState],
    soundMuted: Var[Boolean],
    sendLocationAction: LocationAction => Unit,
  ) =
    // The shared app bar (platform/client): the logo is the way home, then Settings; OpenSpaces'
    // own controls sit before All apps and Sign out.
    com.billding.platform.client.AppBar.withWordmark(
      a(
        href := "/",
        cls := "wordmark",
        cls := tw"shrink-0",
        aria.label := "Winter Tech Forum Open Spaces",
        img(
          cls := "LogoImg",
          cls := tw"size-9 shrink-0 rounded-full shadow-sm ring-2 ring-sunrise-100",
          src := "./wtf-web-nodate.jpg",
          alt := "",
        ),
      ),
      settings(soundMuted),
      span(
        cls := "UserProfileSection",
        cls := tw"flex min-w-0 items-center gap-0.5",
        // Connect Slack, until it's linked (then it's in Settings)
        SlackLinkButton(name.signal.map(_.unwrap), AppState.slackLinked.signal),
        // Location sharing toggle button
        button(
          typ := "button",
          cls := "bar-icon location-toggle",
          cls("location-toggle--active") <-- AppState.locationSharingEnabled.signal,
          aria.pressed <-- AppState.locationSharingEnabled.signal.map(_.toString),
          title <-- AppState.locationSharingEnabled.signal.combineWith(AppState.sharersCount).map {
            case (sharing, count) =>
              if sharing then s"Sharing your location (${count} people sharing)"
              else s"Share your location (${count} people sharing)"
          },
          aria.label <-- AppState.locationSharingEnabled.signal.map { sharing =>
            if sharing then "Stop sharing location" else "Share your location"
          },
          child.text <-- AppState.locationSharingEnabled.signal.map { sharing =>
            if sharing then "📍" else "📌"
          },
          onClick --> Observer { _ =>
            if GeolocationService.isAvailable then
              GeolocationService.toggleSharing(
                sendLocationAction,
                // On stop, send StopSharing action
                sendLocationAction(LocationAction.StopSharing(AppState.name.now()))
              )
            else
              dom.window.alert("Location services are not available in this browser.")
          },
        ),
        // Connection status indicator dot
        ConnectionStatusIndicator.dot(connectionState),
      ),
    ).amend(cls := "Banner")

  /** OpenSpaces' settings, behind the gear in the bar: sound for everyone, admin switches for admins. */
  private def settings(soundMuted: Var[Boolean]) =
    import com.billding.platform.client.Settings
    Settings()(
      Settings.section(
        "Slack",
        SlackLinkButton.settings(AppState.name.signal.map(_.unwrap), AppState.slackLinked.signal),
      ),
      Settings.section(
        "Sound",
        Settings.toggle("Sound effects", soundMuted.signal.map(!_), on => soundMuted.set(!on)),
      ),
      child <-- AppState.isAdmin.map {
        case false => emptyNode
        case true =>
          Settings.section(
            "Admin",
            Settings.toggle("Admin mode", AppState.adminModeEnabled.signal, AppState.adminModeEnabled.set,
              hint = "Show the admin controls on the page."),
            Settings.toggle("Loading preview", AppState.showLoadingPreview.signal, LoadingPreviewToggle.set,
              hint = "Show the loading screen over the page."),
          )
      },
    )

  /** Banner logo only (for simpler contexts) */
  def logo() =
    div(width := "100%",
        img(cls := "LogoImg",
            src := "./wtf-web-nodate.jpg",
            role := "img",
        ),
    )

/** What index.html shows until the app starts. */
object LoadingScreen:
  def show(on: Boolean): Unit =
    Option(dom.document.getElementById("loading-screen")).foreach(el => if on then el.removeAttribute("hidden") else el.setAttribute("hidden", ""))

/** The loading screen, shown on purpose (admins, from Settings). */
object LoadingPreviewToggle:
  def set(show: Boolean): Unit =
    AppState.showLoadingPreview.set(show)
    LoadingScreen.show(show)
