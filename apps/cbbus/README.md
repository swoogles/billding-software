# CB Buses

The unofficial Crested Butte RTA bus schedule and trip planner, at `bus.<domain>`. Not affiliated
with the RTA. Everything runs in the browser from the timetable in `common/`; the server
(`CbBusApp`) only serves the files, and every page path gets the app, since plans and times travel
in the query string. Moved in from WinterTechForum/cb-bus, where its history stays.

| Folder | What |
|---|---|
| `common/` | Stops, routes, timetables and plans, shared by the page and its worker (Scala.js only) |
| `client/` | The page: Laminar, routed by Waypoint. Served at `/compiledJavascript/main.js` |
| `serviceworker/` | Its own worker (not platform/pwa's): versioned offline caches, "Update app", departure reminders |
| `server/` | `CbBusApp`, and the static files in `src/main/resources/cbbus/` |
| `e2e/` | Playwright through the real server: `sbt cbbusE2e/test` |

## Mobile trips and offline use

- **Use this trip now** selects upcoming departures from the bundled timetable, preserving the
  stops, direction and planned stopovers. It changes the working draft; the named saved trip
  changes only after Save. If any ride can't fit today, the whole operation is declined instead of
  wrapping to a past departure.
- Working trips recover from device storage, including edits to saved trips. Named trips stay
  separate templates. Damaged current-trip data is kept under a recovery key without clearing
  saved trips.
- Departure cards show scheduled times in Mountain Time. Stop search also matches landmarks and
  towns. Favorites and recent stops stay on the device.
- On the first online visit, wait for **Available offline**. The worker precaches the app, styles
  and images, including the shell used by shared-trip URLs never visited before.
- Updates install into a separate versioned cache and wait for **Update app**; they never reload an
  open trip. The build (`project/CbBus.scala`) derives the cache version and file list from the
  source inputs, so the page and worker always ship together.

## Working on it

`sbt ~host/runReload`, then http://bus.localhost:8080. The worker isn't registered differently on
localhost, so after changing it, use the browser's "Update on reload" or the **Update app** button.

Known: `MobileOfflineSpec`'s "use now retimes a saved ride" test fails, as it did in the old repo
(the simulated drag doesn't move the wheel). It's marked `TestAspect.failing`.

OneSignal push: the page sets it up only if the OneSignal SDK is loaded, and the `<script>` for it
is commented out in `index.html`, so it's dormant. Its worker stays at
`/push/onesignal/OneSignalSDKWorker.js` (its own scope, so it can't clash with the app's worker).
