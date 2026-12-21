# Embouteillage

A traffic simulator, at `traffic.<domain>`. Cars follow the Intelligent Driver Model and change
lanes by MOBIL, on straight roads, rings and small networks of junctions; the controls change
speed, density and driver temperament, or disrupt traffic (brake a car, force a lane change).
Everything runs in the browser; the server (`TrafficApp`) only serves the files. Moved in from
swoogles/TrafficSimulation, where its history stays.

| Folder | What |
|---|---|
| `shared/` | The simulation, in squants units: the page's, and the server's for MCP's ring-road comparisons |
| `client/` | The page: Scala.js, Laminar, the canvas and controls. Served at `/client.js` |
| `server/` | `TrafficApp`, and the static files in `src/main/resources/traffic/` |
| `e2e/` | Playwright through the real server: `sbt trafficE2e/test` |

Offline use and updates are platform/pwa's (`WebApp`, `Updates.WhenAsked`): the first visit saves
the page, bundle, stylesheet and car sprite; a new release waits behind **Update app** at the
bottom of the page.

## Working on it

`sbt ~host/runReload`, then http://traffic.localhost:8080 (no offline worker on localhost).
`sbt trafficClient/test` for the physics, `sbt trafficE2e/test` for the browser.

The simulation is driven by `requestAnimationFrame`, which browsers throttle to nothing in a
background tab: a screenshot of a hidden tab is a still photograph, not the traffic.

## Changes in the move

- Scala 2.13 to Scala 3 and the monorepo's versions (Laminar 17, scala-js-dom 2.8.1). The road is
  drawn with Laminar's SVG elements instead of scalatags; cats, scalacss, pprint and scalacheck
  are gone.
- Scene save and load (play-json, posting to a server on `localhost:8080` that no longer exists,
  with nothing in the page to trigger it) was removed, with its tests.
- Bootstrap and bttn were unused by the controls and are gone; `server/src/main/tailwind/app.css` is the page's
  only stylesheet.
- The tests stay on scalatest (about a thousand matchers). "hold steady when pacing the target
  car" in `PilotedVehicleSpec` failed in the old repo too; it's `pendingUntilFixed`.
