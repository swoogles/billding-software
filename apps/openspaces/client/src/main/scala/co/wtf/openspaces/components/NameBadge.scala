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
    // The shared app bar (platform/client): the logo is the way home, OpenSpaces' own controls
    // sit before All apps and Sign out.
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
      span(
        cls := "UserProfileSection",
        cls := tw"flex min-w-0 items-center gap-0.5",
        // Slack link button - prominent call to action for unlinked users
        SlackLinkButton(name.signal.map(_.unwrap), AppState.slackLinked.signal),
        // Location sharing toggle button
        button(
          cls := "location-toggle",
          cls := HeaderIcon,
          cls <-- AppState.locationSharingEnabled.signal.map { sharing =>
            if sharing then "location-toggle--active " + tw"bg-sunrise-100" else ""
          },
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
        // Sound toggle button
        button(
          cls := "sound-toggle",
          cls := HeaderIcon,
          cls <-- soundMuted.signal.map { muted =>
            if muted then "sound-toggle--muted " + tw"opacity-60" else ""
          },
          title <-- soundMuted.signal.map { muted =>
            if muted then "Sound off - click to enable"
            else "Sound on - click to mute"
          },
          aria.label <-- soundMuted.signal.map { muted =>
            if muted then "Enable sound effects"
            else "Mute sound effects"
          },
          child.text <-- soundMuted.signal.map { muted =>
            if muted then "🔇" else "🔊"
          },
          onClick --> Observer { _ =>
            soundMuted.update(!_)
          },
        ),
        // Connection status indicator dot
        ConnectionStatusIndicator.dot(connectionState),
      ),
    ).amend(cls := "Banner")

  /** The header's round emoji buttons. */
  private val HeaderIcon =
    tw"grid size-8 place-items-center rounded-full text-base leading-none transition hover:bg-night-50 active:scale-95"

  /** Banner logo only (for simpler contexts) */
  def logo() =
    div(width := "100%",
        img(cls := "LogoImg",
            src := "./wtf-web-nodate.jpg",
            role := "img",
        ),
    )

/** Admin mode toggle - shows at very top, only for admins */
object AdminModeToggle:
  def apply(
    $isAdmin: Signal[Boolean],
    adminModeEnabled: Var[Boolean],
  ) =
    div(
      cls := "AdminModeToggle",
      // Only show for admins
      display <-- $isAdmin.map(if _ then "flex" else "none"),
      label(
        cls := "AdminModeToggle-label",
        input(
          typ := "checkbox",
          checked <-- adminModeEnabled.signal,
          onChange.mapToChecked --> adminModeEnabled,
        ),
        span("Admin Mode"),
      ),
    )

object LoadingPreviewToggle:
  import org.scalajs.dom
  
  def apply(
    $isAdmin: Signal[Boolean],
    showLoadingPreview: Var[Boolean],
  ) =
    div(
      cls := "AdminModeToggle", // Reuse same styling
      // Only show for admins
      display <-- $isAdmin.map(if _ then "flex" else "none"),
      label(
        cls := "AdminModeToggle-label",
        input(
          typ := "checkbox",
          checked <-- showLoadingPreview.signal,
          onChange.mapToChecked --> { checked =>
            showLoadingPreview.set(checked)
            // Toggle the loading screen visibility
            Option(dom.document.getElementById("loading-screen")).foreach { el =>
              if checked then el.classList.remove("loading-screen--hidden")
              else el.classList.add("loading-screen--hidden")
            }
          },
        ),
        span("Loading Preview"),
      ),
    )
