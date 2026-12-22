# List app: starting doc

The family List app that replaces Listonic. This file is the whole brief for the build
run: every decision so far, the order of work, what "done" means, and a status log. Each run
starts with no memory of the planning chat, so **read this file first and keep the Status
section at the bottom current** — it is how a later run (or Bill) picks up where you stopped.

Planned 2026-12-21 with Bill. Build run scheduled for 2026-12-21 ~04:05 local.

## Ground rules

- Read `AGENTS.md`, `README.md` (layout, "Adding an app"), `DEPLOY.md`, and the
  Claude memory folder `~/.claude/projects/-Users-bfrasure-Repositories/memory/` (`MEMORY.md`
  index, especially `lists-app-plan.md`, `push-to-main-when-done.md`, `build-time-guardrail.md`,
  `monorepo-scala3-only.md`, `billding-best-ux-by-default.md`, `agent-friendly-failure-logging.md`,
  `autonomous-ui-work.md`, `billding-deploy-is-manual.md`).
- Commit and push to main after each tested slice; pushing deploys via Fly. Check the deploy
  (Fly check run / `fly releases`), never assume it went out.
- **Other sessions' uncommitted work is in this checkout** (OpenSpaces `ConnectionStatus.scala`,
  `PlaywrightE2ESpec.scala`, platform `LiveUpdates.scala`, `Reconnect.scala`,
  `HANDOFF-ui-consolidation.md`, `.codex-attachments/`, `scratchpad/`). Never stage, revert,
  stash or commit those. Stage only your own files by path. If you must change `LiveUpdates.scala`,
  stop and note it in Status instead.
- Scala 3, shared platform pieces over bespoke code, `tw"…"` styles, structured failure logging.
- If a change reliably doubles worst-case build time, stop and rethink.
- Bill is away. Make taste calls yourself and save phone-size screenshots of them. Only stop for
  things that truly need him (a secret, a paid service, a production-data delete) and log those
  under "Needs Bill".

## Working with subagents

Keep the main context small. You coordinate; subagents build.

- One subagent per slice below, with a short brief: the files/area, the decisions that apply
  (copy them from this doc), and what done looks like (tests pass, screenshots taken).
- Follow the Phase 1 milestone order (each one ships on its own). Run slices in parallel only
  when they touch different files; a platform piece (Toggle, Checklist, Outbox, Web Push) goes
  alone, before the app work that uses it.
- After each slice: read its diff summary, run its tests yourself, commit + push, append a line to
  Status. Don't pull whole files into the main context to review them; ask the subagent.
- When rate limited: finish or revert the slice in flight so main stays green, write Status, stop.

## Phase 1: the planned app (full handoff spec, agreed with Bill)

This is the handoff spec from the planning chat, with the later decisions already applied (the
`list` name, the issued certificate, the iPhone share caveat). Where it and the short notes
elsewhere in this file disagree, this section wins.

### Goal
Build a family-only shopping-list app in the billding-software monorepo. It replaces Listonic.
The main reason is that the Family Feasts → Listonic grocery handoff is clunky: a third-party
embed script, a list picker that can't be removed, and no way to edit items. Feasts must add
groceries to our own "Groceries" list in one tap.

**Guiding rule: minimal bespoke UI logic.** The server does the thinking: parsing, combining
quantities, guessing sections, ordering, and building display text. The browser shows what the
server sends and is built from `platform/client` components. If List needs a UI piece that would
also make sense in another app, build it in `platform/client` (or `platform/pwa`/`platform/hosting`)
and use it from there.

- **Name it `list` everywhere** (Bill: shorter is better): folder `apps/list`, app id `list`, sbt ids
  (`listServer`, ...), resource folder, MCP prefix `list_`, Sql stages `list-<stage>`, title "List".
  Never "lists". Create it with `tools/new-app list "List" --subdomain list.family` (check its
  flags). Scala 3, the shared Deps, and the shared UI/`platform.css`.
- Host: `list.family.billdingsoftware.com`, with `Access.Members(Set("family"))` like Feasts. The
  Fly certificate is already issued (2026-12-21) and DNS already points at Fly; no cert/DNS step left.
- **One household.** There are no family ids anywhere; whoever holds the grant sees the same lists,
  as in Feasts.
- Read first: `README.md` (Layout, Not shared yet, MCP), `apps/feasts` (`Model.scala`,
  `Cookbook.scala`, `Main.scala` `listonicButton`, `FeastsTools.scala`, `FeastsApp.scala`),
  `apps/dance` client to-dos (`Main.scala` around the todo list), `apps/help` `Push.scala` and
  `Browser.scala`, and `platform/*`.

### Platform work first (shared, reusable)
1. **`Toggle`** in Components.scala. Move it out of `Settings.toggle` (Layout.scala), which keeps
   working by calling it: a labelled `role="switch"` input with an optional hint.
2. **`Checklist`** in platform/client. Build it from the dance to-do list and switch dance over to
   it. A row is: tap anywhere to check, a name, an optional line of detail, an optional `Pill`,
   crossed out and dimmed when checked, and an optional tap target that opens a `Sheet`. Rows group
   under `Section` headings.
3. **`Outbox`** in platform/client, next to `Cached`. It queues writes (`put`/`post`/`delete` with ids
   made on the phone, so replaying one does nothing extra) in device storage, replays them in order
   when the connection returns, and exposes `pending: Signal[Int]` for an "offline: N waiting"
   chip. It runs changes on the device immediately so `Cached` views update before the server
   answers. Safari has no Background Sync: replay on open, `online` and `visibilitychange`.
4. **Web Push** in the platform, taken out of `apps/help/Push.scala` and `Browser.scala`. It keeps
   the current design: no data in the notification, generic wording set in the `WebApp`, keys
   sealed in the vault, and only the known push hosts allowed. Help switches over to it unchanged.
   Its API is: subscribe from the browser, `push(toEmails)` on the server, and unsubscribe.

Each of these gets tests and a README entry, and nothing in it is specific to List.

### Decisions (don't revisit)
1. **A fixed Groceries list** that can't be deleted, renamed or archived. Feasts always adds straight
   to it and never shows a picker.
2. **Review in Feasts uses `Toggle`s, not checkboxes.** A checkbox is ambiguous ("need it" or
   "already have it"); a toggle reads as "this will be added". Each toggle starts from the
   ingredient's `onList` flag and affects only this add. There's no amount editing, scaling or
   learning. Then a `Button.primary` reading "Add N to Groceries".
3. **Combine duplicates using squants on the server** (see Quantities).
4. **Undo per recipe.** "Remove Lasagna's items" removes only that recipe's amounts. A combined item
   loses just its part, and hand-typed or checked items are never touched. It appears on the recipe
   page while the recipe has items on the list, and on the list in that recipe's detail or pill.
5. **No meal-plan page.** Recipes are added one at a time.
6. **Live sync plus offline.** Use `LiveUpdates` (`publish("list:<id>")`; the message only says what
   changed) plus `Cached` reads plus `Outbox` writes.
7. **Fast entry.** One text field. On the phone, split on commas and newlines and save each piece
   through `Outbox` exactly as typed. The server parses each piece with the Feasts ingredient-line
   parser (amount, unit, name) and sends back display text. Autocomplete is a row of chips over the
   add bar while typing, from what that same list has had before (never another list's), cached on
   the phone, most frequent and most recent first; a tap adds it.
8. **Aisle sections, learned per-store order, and aisle lock-in.**
   - Fixed sections: Produce, Bakery, Meat & Seafood, Dairy & Eggs, Frozen, Pantry, Snacks,
     Beverages, Household, Personal care, Other. The server guesses the section with a keyword
     dictionary. One tap opens a `Sheet` of `Pill`s to change it, and the change is remembered for
     that item name.
   - The server learns each store's section order from the order things get checked off during a
     trip.
   - **Lock-in prompt:** after you check off an item that has no locked aisle at the current store,
     a non-blocking `Toast`-style prompt asks "What aisle are you on?" with a number field and Skip.
     The answer locks that item's aisle at that store. Locked aisles win over learning when sorting:
     locked items sort by aisle number, and the rest by learned section order. It's never asked
     again for that item at that store. Locked aisles can be edited in the item's `Sheet`.
9. **Multiple lists** (create, rename, archive). Each item shows who added it and has an optional
   note, both edited in a `Sheet` with `Field`s. No photos.
10. **Trips.**
    - "Start shopping" picks the store from a `Sheet` of `Pill`s, which you can add to. (Phase 2 #7
      adds picking the nearest saved store automatically.)
    - Checked items move, crossed out, to one "Done" group at the bottom (no sections in it).
    - "Done shopping" moves them into history with the store and time, and feeds the store order.
11. **Claude tools.** Add `list_get_items` and `list_add_items` using the `AppTool` pattern. Change
    `feasts_prepare_groceries` so it adds straight to Groceries (only when the user asks for that),
    and drop the Listonic MCP instructions. (Phase 2 #2 adds the write permission.)
12. **No migration.** Once List ships, remove Listonic entirely: the script tag in
    `apps/feasts/.../index.html`, `listonicButton`, `toListonicItems`/`forListonic` if nothing else
    uses them, the README mentions, and the tool descriptions.
13. **Share into the list.** Set `acceptsShares` in List's `WebApp`. Shared text opens List with the
    parsed items shown as `Toggle`s, all on, plus "Add N to Groceries". A list can be picked in a
    `Sheet`. This works on Android only: iOS doesn't support Web Share Target, so on iPhone the Siri
    Shortcut from Phase 2 #1 doubles as the share-sheet entry.
14. **"Someone's shopping" heads-up.** "Start shopping" sends one Web Push to the rest of the family,
    with fixed wording like "Someone's heading to the store: add anything now". Everyone can turn it
    off with a `Settings.toggle`.
15. **Undo instead of confirmations.** These all happen immediately and show a `Toast` with Undo:
    deleting an item, checking off, Done shopping, and removing a recipe's items. There are no
    confirmation dialogs anywhere.

### Quantities (squants, on the server only)
Squants lives only on the server, never in the browser build. Put it in a small server-side module
that Feasts can also use.

- **Parse.** Turn `(amount, unit)` into one of the following, using the unit names Feasts already
  knows (`Cookbook.Units`):
  - **Volume**: US customary (`Teaspoons`, `Tablespoons`, `UsCups`, `FluidOunces`, `UsPints`,
    `UsQuarts`, `UsGallons`) plus `Millilitres` and `Litres`.
  - **Mass**: oz, lb, g, kg. "oz" means weight and "fl oz" means volume.
  - **Count**: no unit.
  - **Opaque(unit)**: clove, can, bunch, pinch, package. These add up only with the exact same unit.
  - **None**: no amount.
- **Combine.** Add up within each kind. Never convert between volume and mass. Kinds that can't
  combine show side by side ("2 cups + 200 g").
- **Display.** If every part used the same unit, keep it. Otherwise pick the unit in the largest
  part's system (US or metric) that gives a number around 1–4 with clean cooking fractions:
  3 tsp → 1 tbsp, 16 tbsp → 1 cup, 24 oz → 1½ lb, 1500 g → 1.5 kg. Reuse `Cookbook.Amounts.format`
  and `Units.format`.
- **Keep the parts.** Store every part with its original amount and unit, and work out the total
  when needed. Never store only the sum.
- **Tests.** Table-driven tests: tsp+tbsp, cups+ml, oz+lb, cup+g staying separate, can+can, can+cup
  staying separate, removing one part, and awkward sums like 1⅓ cup + 1 tbsp.

### Data model (rough)
- `ShoppingList(id, name, kind: Groceries | Custom, archived, createdAt)`
- `Item(id, listId, name, key, section, note, addedBy, checked, checkedBy, checkedAt, createdAt)`.
  `key` is the normalized name.
- `Part(id, itemId, source: Manual(email) | Recipe(recipeId, title), amount, unit, addedAt)`
- `Trip(id, listId, store, startedBy, startedAt, doneAt)`
- `CheckEvent(tripId, itemKey, section, seq)`, which feeds learning.
- `HistoryEntry(key, displayName, section, store, boughtAt)`
- `SectionOverride(key, section)`
- `AisleLock(store, key, aisle)`
- `StoreOrder(store, section, avgRank, samples)`

Rules:
- **Merging:** a new part attaches to an *unchecked* item on the same list with the same key. If the
  only match is already checked, start a new line.
- **Re-adding a recipe** replaces that recipe's parts, so double taps are harmless.
- **The server's list response is ready to draw:** sections in order, and each row with
  `displayText`, `amountText`, sources and who added it. The client doesn't sort or format.

### Feasts → List
- List provides a small server-side interface, `Groceries.addRecipe(recipeId, title, items)`,
  `removeRecipe(recipeId)` and `recipeStatus(recipeId)`, which Feasts' server calls in-process,
  since both run in one host. That avoids an HTTP API and a second sign-in check between apps.
  Confirm this fits the wiremap rules first; if it doesn't, fall back to an internal route.
- Feasts recipe page: replace `listonicButton` with the `Toggle` list and "Add N to Groceries".
  After adding, show "On Groceries ✓" and a quiet "Remove Lasagna's items" button that gives a
  toast with Undo. Keep the `#groceries` deep-link scroll.

### Conventions
- Log every failure in a structured way (`Sql` steps named `list-<stage>`, plus upstream errors),
  and check config when the app starts.
- If a change reliably doubles worst-case build time, stop and rethink it.
- Tests use platform/testkit (`Calls`, `LocalServer`, `Chromium.phone`). Take screenshots at phone
  width.
- Commit and push to main once each milestone is tested. A push deploys through the Fly GitHub
  link, so confirm it with the Fly check run or `fly releases`.
- Update the README apps table, the MCP section, and "Not shared yet" (remove Web Push from Help's
  copies once it's extracted).

### Milestones (each one can ship on its own; build in this order)
1. Platform: `Toggle`, `Checklist` (dance switched to it).
2. The quantities module and its tests.
3. List core: lists, items, fast entry and datalist, Sheets, sections and overrides, trips, Done
   shopping and history, LiveUpdates and Cached, Toast-undo.
4. The Feasts handoff: toggles, combining, undo per recipe. Remove Listonic.
5. Platform `Outbox`; List offline.
6. Store-order learning and the aisle lock-in prompt.
7. Share target.
8. Extract Web Push to the platform (Help switched to it); the "someone's shopping" heads-up.
9. MCP tools and the `feasts_prepare_groceries` change.

Done for Phase 1: all nine milestones shipped; `sbt listServer/test` and the touched apps' tests
pass; an e2e at phone size (390×844) covers add → merge → check off → done shopping; the Feasts
handoff works end to end; it is deployed and the production page loads.

## Phase 2: chosen extras (after Phase 1 works), until finished or rate limited

Bill picked these on 2026-12-21. Build them in this order.

**#5 App-like polish.** Home-screen badge with the unchecked count (`navigator.setAppBadge`;
works for installed PWAs, iOS included once notifications are allowed). Manifest shortcuts
("Add to Groceries", "Start shopping"; Android only). View Transitions between screens. The add
bar stays at the bottom in the thumb zone. Optimistic UI everywhere.

**#6 A simpler screen, with a choice of mode.** Default is "grocery mode": opens straight to
Groceries, no list picker visible, swipe to check off/delete, everything in thumb reach. A
setting (remembered per person) switches to "all lists" mode for the other kinds of lists
(Christmas, packing, to-dos): a list overview with each list's own look (a packing list
doesn't need aisles; a gift list might group by person). Grocery mode stays the default.

**#1 Voice add with Siri.** An endpoint that adds parsed text to Groceries (or a named list),
for an iOS Shortcut ("Hey Siri, add milk and eggs"). Shortcuts can't do the cookie sign-in, so:
a per-person "Shortcut key" made in Settings, shown once, stored hashed, revocable, and only able
to add items. Include an in-app page with step-by-step setup (and an iCloud Shortcut link if one
can be made without Bill; otherwise list making it under "Needs Bill"). The same Shortcut doubles
as the iPhone share-sheet target (iOS doesn't support Web Share Target).

**#2 Add from Claude.** On top of #11: a write permission on the root MCP connection, "Add to
family lists" (optional, unchecked, like "Add family sayings"); `list_add_items` takes text or
items and a list name (Groceries by default). Check that "add what we need for tacos" works as
`feasts_list_recipes` → `feasts_prepare_groceries` → items on Groceries. Update the README's MCP
section.

**#7 Store awareness, web only (no native apps).** What a PWA can and can't do (check each
against current WebKit/Chrome behavior before building on it):
- Can: foreground geolocation while the app is open → pick the nearest saved store
  automatically for aisle order and the lock-in prompt (a store is saved once with "I'm at this
  store"). Screen Wake Lock while shopping. Web Push for the "started shopping" heads-up.
  Outbox flush on open/`online`/`visibilitychange` (Safari has no Background Sync).
- Can't: background geofencing / "you arrived at the store" on iPhone or Android from a web app.
- Optional, user-installed: an iOS Shortcuts arrival automation that opens
  `…/?shopping=<store>`. Document it on the same setup page as #1; don't depend on it.

Experiments beyond this list (other redesigns, new integrations) go on their own branches
(`list-exp-<name>`), not main, each with before/after screenshots in Status, so Bill can pick.

## Needs Bill

(Things only Bill can do. Add them here as you find them.)

- **Siri Shortcut:** on your iPhone, follow list.family.billdingsoftware.com/siri to build "Add to groceries" (Settings → Siri & Shortcuts → make your key), check "Hey Siri, add to groceries" and the share sheet, then share the Shortcut as an iCloud link (it holds no key; each person pastes their own) so it can go on the /siri page. The iOS menu names on that page were written without an iPhone to check them.
- **Claude writes:** re-authorize the root MCP connection and tick "Add to family lists", then try "add what we need for tacos".
- **Screen-on in the installed iPhone app:** Wake Lock works in Safari tabs but was reported broken in Home Screen apps (WebKit bug 254545); check on your phone while shopping.
- **Real-phone checks:** the heads-up push (turn it on in List Settings on two phones, Start shopping on one), the Home Screen badge (iOS needs the app installed and notifications allowed), swipes, and the share target on Android.

## Status

- 2026-12-21 01:05 — Plan written. Nothing built yet.
- 2026-12-21 — Renamed to `list` everywhere; Fly cert for list.family.billdingsoftware.com issued.
- 2026-12-21 — Full handoff spec merged in as Phase 1 (15 decisions, quantities, data model, 9 milestones).
- 2026-12-21 — Build run started. M1 shipped f7aa84e: platform `Toggle` and `Checklist` (dance to-dos switched; ⋯ opens a Sheet for edit/remove instead of inline edit). Fly deploy ✓.
- 2026-12-21 — M2 shipped 0e36974 (+ a023247 build fix): `apps/list` scaffold (family only) and `Quantities` (squants, server only, in listServer; listServer depends on Feasts' shared parser, Feasts' server will depend on listServer). 26 table tests. First deploy failed (Docker's dependency step loads build.sbt without apps/, so `feasts.shared.get` threw); fixed, deploy ✓, list.family answers 401 behind the gate like Feasts.
- 2026-12-21 — M3 shipped d669c93: List core (lists, items, fast entry + datalist, sections/overrides, item Sheet, trips, Done shopping → history, LiveUpdates + Cached, Toast undo, `Groceries` interface). 39 server tests + phone e2e (add → merge → check → done → undo). Fly deploy ✓. Screens: test-output/list/m3-*.png.
- 2026-12-21 — M4 shipped a59b9dc: Feasts recipe page Toggles → "Add N to Groceries" → "On Groceries ✓" + "Remove <recipe>'s items" (Toast Undo); in-process `Groceries` (feastsServer depends on listServer by name via `serverDependsOnApps`); Listonic removed everywhere. feastsE2e added. Fly deploy ✓.
- 2026-12-21 — M5 shipped 842a032: platform/client `Outbox` (queued idempotent writes in localStorage, optimistic Cached updates, replay on start/online/visible, "Offline · N waiting" chip); every List write goes through it; offline e2e. Fly deploy ✓. Not tried on a real iPhone.
- 2026-12-21 — M6 shipped bfecce5: learned per-store section order (Done shopping averages first-check order; Undo subtracts exactly), aisle lock-in via platform `Ask` prompt; Skip is remembered per store+item (taste call: asking about produce every trip would nag); locked items group as "Aisle N" during a trip. Canned tomatoes → Pantry. Fly deploy ✓.
- 2026-12-21 — M7 shipped 5e54479: share target (/share, Android only), pieces previewed by server `/api/parse` as Toggles, list picker Sheet. Not tried on a real Android share sheet.
- 2026-12-21 — M8 shipped 3527f91: Web Push extracted to new `platform/push` (Vault, WebPush, PushSubscriptions, Pusher) + platform/client `Push`; Help reads its same keys/subscriptions unchanged; List seals its own with a vault derived from AUTH_SIGNING_KEY (no new secret). "Someone's heading to the store" push once per trip; Settings gear toggle. Fly deploy ✓ (help + list schemas migrated). Real pushes on phones not verified.
- 2026-12-21 — M9 + Phase 2 #2 shipped 2571de6: MCP `list_lists`, `list_get_items`, `list_add_items`; new optional permission "Add to family lists"; `feasts_prepare_groceries add=true` adds as the recipe. Host test runs the taco chain (list recipes → prepare → add → on Groceries). Not tried with a real Claude client (needs re-authorizing the root connection with the new checkbox).
- 2026-12-21 — Phase 1 done: all nine milestones deployed; production list.family page loads signed in at 390x844 (empty Groceries; no test data put in production).
- 2026-12-21 — Phase 2 #5 shipped 0127a7b: `Pwa.badge` (unchecked Groceries count), `WebApp.shortcuts` (Add to Groceries, Start shopping), Router view transitions for every Router app, `Pwa.Keyboard` keeps bottom bars above the keyboard for every app, optimistic recipe-removal Undo. Real iPhone badge/keyboard and Android shortcuts not verified.
- 2026-12-21 — Phase 2 #6 shipped 90ead4b: grocery mode default (no picker, swipe right to check / left to remove with Undo — generic `Checklist` swipe option); per-person "Show all my lists" (UserDoc) → overview of list cards; list kinds drawn by the server: shopping (grocery behavior; old custom lists migrated to it), packing (Uncheck all), gifts ("Ana: scarf" groups by person), to-do (typed order, done fold). Fly deploy ✓. Real-finger swipes on iPhone not verified.
- 2026-12-21 — Usage limit hit mid Phase 2 #1 (Siri); resumed after the 09:00 reset.
- 2026-12-21 — Phase 2 #1 shipped 3dc691f: Siri/Shortcuts add via a per-person add-only key (SHA-256 stored, shown once, revocable) at `POST /shortcut/add` (List's only `publicPaths` route; unauthenticated → 401, checked in production), grant re-checked per use, 30/min; dictated "milk and eggs" splits; /siri setup page. Fly deploy ✓.
- 2026-12-21 — Phase 2 #7 shipped 64c0907: store spots ("I'm at this store", stores only, never people), server picks the nearest saved store within ~300 m for a one-tap start, platform/client `WakeLock` during trips (setting, default on), `?shopping=<store>` preselects for an optional iOS arrival automation (documented on /siri). Testkit fix: e2e sign-in now reaches WebSockets, and an e2e confirms a Shortcut add shows live on an open page. Fly deploy ✓, V7 migrated.

### Final report (2026-12-21)

**Shipped (all deployed via Fly, each checked on its commit's Fly.io check run):**
Phase 1 — M1 f7aa84e (Toggle, Checklist), M2 0e36974 + a023247 (scaffold, squants Quantities), M3 d669c93 (List core), M4 a59b9dc (Feasts handoff, Listonic removed), M5 842a032 (platform Outbox, offline), M6 bfecce5 (store order learning, aisle prompt), M7 5e54479 (share target), M8 3527f91 (platform/push, heads-up), M9 2571de6 (MCP tools + "Add to family lists" permission = Phase 2 #2).
Phase 2 — #5 0127a7b (badge, shortcuts, view transitions, keyboard-aware bars), #6 90ead4b (grocery mode + swipe, all-lists mode with kinds), #1 3dc691f (Siri Shortcut key), #2 with M9, #7 64c0907 (store awareness, wake lock).

**Verified:** each slice's tests rerun by the coordinator before commit (final: listServer 73, listE2e 10 at 390x844 incl. add → merge → check off → done shopping, offline, aisle prompt, share, swipe, shortcut, nearest store; feastsServer/E2e, helpServer/E2e, santaE2e, platformClient/Pwa/Push/Auth, host incl. the MCP taco chain). Screenshots in test-output/list/ (not committed). Production: list.family loads signed in at phone size (empty Groceries; no test data put in production); `/shortcut/add` without a key answers 401; every migration (V1–V7) applied on deploy.

**Not verified (needs real phones / Bill):** see Needs Bill — push notifications and the Home Screen badge on phones, Siri + the Shortcut and its iOS menu names, the Android share sheet and shortcuts, finger swipes, keyboard behaviour, Wake Lock in the installed iPhone app, GPS accuracy in stores, the iOS arrival automation, and Claude adding through a re-authorized connection.

**Left:** nothing from Phase 1 or Phase 2. Small known edges: the all-lists overview refreshes counts on navigation/visibility, not live; Done-shopping Undo can 404 if two phones started different trips at once; no list-exp-* experiments were made.
