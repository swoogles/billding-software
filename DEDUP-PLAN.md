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

## 9. Client helpers (`platform/client`) — `UserDoc`, `Cached`, `Http.remove`, `Router` done 2026-12-11
- Discuss still uses raw `dom.fetch` (15 calls) instead of `Http` (`Http.remove` handles a 204).
  Feasts' import keeps its own fetch on purpose (a 90 s abort for Claude).

## Later / only when needed
- Shared invite links: Sayings (one-time) and Discuss (reusable) differ; extract when a third app
  needs invites.
- OpenSpaces' `PlaywrightE2ESpec` still has its own server and Chromium setup; move it to
  platform/testkit (`LocalServer`, `Chromium`) when it is next touched.
- `Router` (platform/client): Feasts and Lines use it. Sayings (hash views), Discuss and OpenSpaces
  still hand-roll pushState/popstate; move them when they're next touched.
