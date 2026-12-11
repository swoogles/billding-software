# Deduplication plan: making a new app cheap

Goal (Bill, 2026-12-11): spin up a new app on a whim. Today a new app touches ~18 files in 6
places (see the Move the Butte commits). Each item below removes copy-paste across apps.

**How to work this file:** do the items roughly in order, push to main after each one (a push
deploys), and **delete an item's section the moment it's live**. Delete this file when it's empty.
Several sessions will work through it; this file is the handoff, so keep it current.

## 4b. Leftovers from `context.database` (done 2026-12-11 for the seven apps)
- OpenSpaces still opens its own Hikari pool (`apps/openspaces/.../db/DbConfig.scala`); move it to
  `context.database("openspaces")` if its schema/search_path allow.
- Optional: one pool for the whole host instead of one per app (needs `SET search_path` per
  checkout; weigh cross-app contention first).

## 1. `tools/new-app` scaffold (registration is done)
The host finds apps itself and `Apps.client/server` wire the usual deps (2026-12-11). Left: a
`tools/new-app <app> "<Title>" <subdomain>` script that writes a working app (HostedApp + WebApp,
an API using `Requests`, a client using `Page`/`AppBar`, icon.svg + icons, app.css, a test, the
three build.sbt lines and a README row). Best after item 3 so the starter app can save something.

## 3. Per-person JSON document (`UserDoc[A]`) with `GET/PUT /api/me`
Generalize Dance's `PeopleStore` + `mine`/`save`: one validated JSON doc per signed-in person,
no SQL needed. Small "picks / to-dos / tracker" apps need no server code.

## 9. Client helpers (`platform/client`)
- `App.start(name)(view)`: offline registration + render into the root (apps use `#app` vs `#root`).
- `Cached[A](key, url)`: device copy first, then refresh (School, Feasts, Dance, Sayings hand-roll it).
- A small router (five clients hand-roll pushState/popstate). Discuss and Feasts still use raw
  `dom.fetch` instead of `Http`.

## 6. Store helper `Db.run(stage)` / `Db.tx(stage)`
Eight app stores + two in auth each write `withConnection`; School and Santa hand-roll
commit/rollback. Consistent stage logging on every query failure.

## 7. `platform/testkit`
`call(routes, method, path, as)` is copied in 3 specs; the Playwright harness (serve on port 0,
launch Chromium) 4 times; cb-bus and Embouteillage have identical `StaticServer.scala` and
near-identical `*AppSpec`.

## 8. `WebApp.static(shell)` for browser-only apps
cb-bus and Embouteillage each carry `serve(path)` with traversal checks, a content-type table and
the page fallback.

## Later / only when needed
- Icons from `icon.svg` at build time (would add node to the build; the scaffold can run
  `tools/pwa-icons.mjs` instead).
- Shared invite links: Sayings (one-time) and Discuss (reusable) differ; extract when a third app
  needs invites.
