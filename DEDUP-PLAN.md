# Deduplication plan: making a new app cheap

Goal (Bill, 2026-12-11): spin up a new app on a whim. Today a new app touches ~18 files in 6
places (see the Move the Butte commits). Each item below removes copy-paste across apps.

**How to work this file:** do the items roughly in order, push to main after each one (a push
deploys), and **delete an item's section the moment it's live**. Delete this file when it's empty.
Several sessions will work through it; this file is the handoff, so keep it current.

## 2. `index.html` generated from `WebApp`
Seven near-identical 21-line pages repeat the title/theme color/short name `WebApp` already has.
Generate the page; have `web.routes` serve `/`, `/client.js`, `/app.css` by default.

## 4. Apps get their database and Claude from `AppContext`
Seven apps repeat: `DbSettings.fromEnv` + config-error logging + `Database.pool(settings.inSchema)`
+ `Database.migrate`; School and Feasts repeat the same for `Claude.fromEnv`. Make it
`context.database(schema)` / `context.claude`, and let the host hold one pool for everyone
(today each app opens its own pool of up to 5 connections to Neon).

## 5. Shared API kit (`platform/hosting`)
Six apps define their own `Refused`, `refuse`, `handle(stage)`, `email(request)`, `body[A]`,
`uuid`. Extract to one place (same error JSON and failure logging everywhere).
Bug risk to fix with it: `Emails.canonical` is applied by hand — Santa, Sayings, Lines, Dance do;
Feasts, School, Discuss use the raw email. Make `SignedInUser.email` canonical.

## 1. `newApp` scaffold + one-line registration
An app is registered in 3 places (`build.sbt` entries, `host` dependsOn, `host/.../Main.scala`
list). Add an `Apps.app(...)` helper and a generated app list for the host, then a
`tools/new-app` script that writes a working app (HostedApp, page, icon, test, README row).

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
