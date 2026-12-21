# billding-software

All of Bill's small apps in one sbt build, so a fix or upgrade reaches every app at once.

| App | Path | Status |
|---|---|---|
| OpenSpaces | `apps/openspaces` | `openspaces.<domain>`, anyone signed in (GitHub preferred, Google as fallback), then its own approval list. Moved in from swoogles/OpenSpaces; its own docs live in that folder and still describe its old standalone deploy |
| DistributedDiscussion | `apps/distributeddiscussion` | `discuss.<domain>`, asynchronous podcasting. Anyone signed in can join a discussion through an invite link; only people granted the app start discussions. Recordings live in `DD_AUDIO_DIR` (a Fly volume in production) and ffmpeg cleans them up. Moved in from swoogles/DistributedDiscussion |
| Sayings | `apps/sayings` | `sayings.<domain>` (the old `sayings.family.<domain>` forwards there). Families write down the funny and sweet things their kids say, with photos (on the volume, `SAYINGS_DIR`). Invite-only: one-time links to join a family or start one; the family group can start one directly. A family can share its sayings with another, which that family must accept; photos never leave their family. Our sayings from the old email thread live in the founding family (moved in by `FamilyStore.adoptOrphans`) |
| Family Feasts | `apps/feasts` | `feasts.family.<domain>`, family only. The family's recipes, cook mode, Add to Groceries (each ingredient a toggle; the List app holds Groceries), and recipe import from photos or links (read by Claude). Moved in from its own Firebase/React app (swoogles/familyfeasts), which now only redirects here |
| List | `apps/list` | `list.family.<domain>`, family only. The family's lists: opens straight to Groceries (filled from Feasts in one tap; swipe right to check off, left to remove), aisle order learned per store; "Show all my lists" in Settings (per person) opens an overview of every list instead, each in its own look (shopping, packing with Uncheck all, gifts grouped by "Name: gift", to-dos); share a recipe or note into it from Android's share sheet to pick what to add; a heads-up notification when someone starts shopping (Settings, per person); "Hey Siri, add to groceries" through an iOS Shortcut with a per-person Shortcut key (Settings → Siri & Shortcuts, setup steps at `/siri`; see MCP below); store awareness, web only: "📍 I'm at this store" while shopping saves that store's spot (stores' coordinates only, never people's), then Start shopping (and `?shopping=1`) takes one foreground location reading when location is already allowed (or after "Use my location") and has the server (`POST /api/stores/nearest`) offer the nearest saved store within ~300 m, accuracy-aware, for one tap; the screen stays on while a trip is open (Settings → Keep screen on while shopping); and an optional iOS arrival automation opens `/?shopping=<store>` with that store ready to confirm (steps on `/siri`; web apps can't geofence in the background). Being built; see LIST-PLAN.md |
| School | `apps/school` | `school.family.<domain>`, family only. Our daughter's school: the coming lunches, read by Claude from the district's monthly menu PDF (shared or pasted in, since the school's page blocks servers). More school things to come |
| CB Buses | `apps/cbbus` | `bus.<domain>`, public. The unofficial Crested Butte RTA schedule and trip planner, all in the browser from a bundled timetable, and usable offline. Moved in from WinterTechForum/cb-bus (Netlify), which keeps its history |
| Embouteillage | `apps/traffic` | `traffic.<domain>`, public. A traffic simulator: rings, streets and junctions of cars driving by the Intelligent Driver Model and changing lanes by MOBIL, with controls to disrupt them. All in the browser, usable offline. Moved in from swoogles/TrafficSimulation (Netlify, www.whywestopped.com), which keeps its history |
| Secret Santa | `apps/santa` | `santa.<domain>`, anyone in an exchange (sign in with the email the organizer listed); starting one is admin-only for now. Draws names, emails each giver their person (spaced out, from the host's SMTP account), and keeps each year's draw for wish lists, "I bought it", and reminders; the organizer sees who's behind, never who has whom. Moved in from swoogles/SecretSanta, whose scripts it replaces |
| Learn your lines | `apps/lines` | `lines.<domain>`. Memorize a part: pick a play and your character, then see your lines whole, blank with the cues around them, as the first word of each sentence, or as first letters (tap a word to see it); narrow it to a span of scenes; or have the browser read the other parts aloud and say yours. Eleven Shakespeare plays open to anyone, offline too; signed in, you can add your own scripts, private to you. The revival of memorizemylines.com (swoogles/PublicDomainScripts; the domain itself has lapsed) |
| Move the Butte | `apps/dance` | `dance.<domain>`, anyone signed in. One page for the show: the countdown to opening night, the dates for the pieces you pick (Uprising, Roller Disco), rehearsals left, the leaders' teaching videos, links, and to-dos you tick off. The schedule lives in `Butte.scala`; edit and push to change it |
| Help | `apps/help` | `help.<domain>`, app grant required. Private check-ins and a personal library. |
| TRMNL | `apps/trmnl` | `trmnl.<domain>`, anyone signed in. The e-ink display by the door: what it shows, and when |
| Sign-in | `platform/auth` | `auth.<domain>`: central sign-in, and `/admin` to manage who can use what |

## Layout

- `project/Deps.scala`: every library and Scala version. Bump versions here, nowhere else.
- `build.sbt`: every app's subprojects. Subproject ids carry the app's name as a prefix (`openspacesServer`, `openspacesClient`, ...).
- `apps/<app>/`: one folder per app, with its docs, its local `.env` (gitignored), and its subprojects.
- `platform/hosting`: the `HostedApp` contract and the host that picks an app by the request's `Host` header. Also `LiveUpdates[K, M]`, changes pushed to open pages over a WebSocket instead of polling: `publish(key, message)` when something changes, `publishAfter` for something that runs out on its own, and `watch(key, hello)` as the route a page connects to (behind the app's own access check). Messages say what changed; pages fetch it through the API (Discuss).
- `platform/auth`: central sign-in (the auth server, grants, and the gate in front of members-only apps).
- `platform/db`: `UserDocs`, one JSON document per signed-in person with `GET/PUT /api/me` and no SQL of the app's own (platform/client's `UserDoc` is its browser half, kept on the device too; Move the Butte uses them); `Sql(ds, app)` for a store's own queries (`db(stage) { c => ... }` on a blocking thread, `db.tx(stage)` for all-or-nothing, failures logged with stage `<app>-<stage>`); `context.database(schema)` at startup gives an app its pool with its migrations applied; the shared Postgres pool (its tests' `TestDatabase` gives any app's tests a throwaway database in the local Postgres); each app migrates its own schema from `classpath:db/<schema>`. An app whose SQL doesn't name its schema opens its pool with `DbSettings.inSchema(schema)`.
- `platform/testkit`: what every app's tests share (each server gets it for tests; an e2e project made with `Apps.e2e(app, server)` too): `Calls.call(routes, method, path, as = Some(email))` calls an app's routes signed in as the gate would; `LocalServer.serve(routes)` (or `start`, outside ZIO) puts its real server on a free port, and `LocalServer.serveAt(base => routes)` binds first for routes that need their own address (`AppContext(base)`); `Chromium.layer` is a suite's browser (`HEADLESS=false` to watch); `Chromium.use`, `Chromium.phone(browser, email)` and `Chromium.shot(page, name)` for Playwright (`phone` also sets its sign-in as a cookie that `LocalServer` turns back into the gate's header, since Chromium sends no extra headers on a WebSocket handshake: without it, live updates in e2e tests are refused as signed out).
- `platform/pwa`: makes an app installable and open with no signal. A `WebApp` (name, colors, share target or not, Home Screen icon `shortcuts` such as List's "Add to Groceries" → `/?add=1`) generates the manifest and service worker and serves the icons; also the app's `page` (never cached by the browser) and other files, and for an app that runs all in the browser `web.files`, which serves its resource folder with the page for every other path (cb-bus, Embouteillage). By default each launch fetches the newest files when the network answers in a few seconds; `updates = WebApp.Updates.WhenAsked` (cb-bus and Sayings) instead keeps each release whole in its own cache, opens from it instantly, and offers new releases as "Update app". Every app's worker also brings the app back when one of its notifications is tapped.
- `platform/client` (Scala.js): what every app's browser code shares: `Pwa.registerServiceWorker()`, or `Pwa.Offline.register()` for a WhenAsked app with `Pwa.Offline.status()` (offline readiness and "Update app") or just `Pwa.Offline.updateButton()`; `Pwa.Notifications` (ask, show, replace by tag, close); `WakeLock.whileTrue(signal)`, a screen wake lock held while the signal is true and the page is visible (asked for again when the page is shown, released when the element unmounts; feature-detected, refusals ignored; List's open trip); `Pwa.badge(n)`, the number on the installed app's icon (0 clears it; List's unchecked Groceries); `Pwa.Keyboard`, started by `Offline.register`, which sets `--keyboard-inset` and `data-keyboard` on `<html>` while the on-screen keyboard is up, so bars fixed along the bottom (Undo, Ask, List's add bar) ride above it; `Push.supported`, `Push.subscribe(keyPath)` (asks permission from a tap; the endpoint for the app to save, or None) and `Push.unsubscribe()`, the browser half of platform/push; `Pwa.signIn()` for a page behind sign-in whose API answered 401, since a page served from the saved copy never meets the server's redirect (it goes through the gate's `/auth/signin`); `AllApps.link()`, the way back to the launcher (the host redirects `/auth/apps` there for public and signed-in apps alike); `AppBar(name)`, the bar across the top (wordmark, Update app, All apps, Sign out); and `Http.get/post/put/delete` (and `Http.remove` for a DELETE answered with no body), JSON calls to the app's API with errors in words; `Cached[A](key, path)`, something read from the API and kept on the device (shown at once and offline, refreshed when the signal returns); `Outbox(app)`, its other half for writes: each `post`/`put`/`delete` is kept on the device, shown at once (`optimistic = cached.update(...)`) and sent in order when it can be (on opening, `online` and the page being shown again, since Safari has no Background Sync), a 4xx dropped and reported, with `pending` and `chip` ("Offline · 2 waiting"); ids are made on the phone so a write sent twice does nothing extra (List's writes all go through it); `UserDoc[A]`, the person's saved document; `Router[R](parse, url)`, pages at real URLs without reloads (`signal`, `go`, `link`; Feasts and Lines), each new page cross-faded in with a View Transition where the browser has them (not for `replace`, reduced motion, or iOS's own swipe back; `Router.transition { ... }` for a screen change of the app's own); `LiveUpdates.connect[A](path)(onMessage)`, the browser half of platform/hosting's `LiveUpdates`: reconnects by itself (backoff, and at once when the network returns or the page is shown), with `connected` and `close()`; and the pieces a page is built from (Components.scala): `Page`, `Button`, `Actions`, `Card`, `Section`, `Field`, `Toggle` (an on/off switch with a label and hint; `Settings.toggle` is it), `Pill`, `Text`, `Notice` and `Loaded` (Loading…, the error, or the page); `Undo` ("Item removed · Undo" along the bottom for a few seconds, instead of asking first); `Ask` (a short question along the bottom that doesn't block the page: one field, optionally numeric, with Save and Skip; a newer question replaces it, and it sits above Undo; List's "What aisle is milk on?"); `Sheet` (a panel up from the bottom, Layout.scala); and `Checklist` (rows to tick off under headings: a tap anywhere ticks, crossed out once done, an optional detail line and pill, an optional ⋯ that opens the row without ticking it, ticked rows in place or folded under "Completed (n)"; rows keyed so they update in place; Move the Butte's to-dos). For moving and picking things in a picture on a phone: `Trackpad` (slide anywhere on a pad to move what's picked by relative amounts in your own units, snapped to a step, with edge-tap nudges and an optional buzz; Move the Butte's formation editor), `Nearest.pick` and `Nearest.Chooser` (a tap takes the nearest thing, or asks which of the few under the finger), `History` (undo), `Strip` (a snapping row of cards, the current one centred), `Stepper` (‹ label ›) and `Toast` (a moment's message). A page drawn on the server uses platform/pwa's `StaticPage` for the same bar and styles. Their look is `/platform.css`, which platform/pwa serves to (and keeps offline for) every WebApp: color tokens, the bar, buttons, inputs, cards and pills. Load it before the app's own stylesheet and override the tokens there (every app but cb-bus, OpenSpaces and Embouteillage does). Its element rules use `:where()`, so any class of the app's wins.
- `platform/push`: Web Push for any app (Help's reminders, List's shopping heads-up). Payload-free: the push is an empty request, and the service worker shows the fixed wording in the app's `WebApp(push = Some(WebApp.PushNotice(body, url, tag)))`, so nothing personal leaves the server; only the Chrome, Firefox and Safari push services are allowed (`WebPush.valid`). `WebPush.load(ds, app, vault, context.publicUrl)` makes the VAPID keys on first start and keeps them in the app's `push_key` table, the private key sealed in a `Vault` (AES-GCM, label-bound); `push.send(endpoint)`. For "notify these people": `PushSubscriptions(ds, app, vault)` (`save`/`remove`/`has`, one subscription per person in the app's `push_subscriptions` table, sealed) and `Pusher(subscriptions, push.send, app).push(toEmails)`, which forgets subscriptions the push service says are gone and logs other failures (stage `<app>-push`). The app's migration creates both tables (DDL in the scaladoc). An app with no key of its own uses `Vault.derived(context.env, app)`, derived from `AUTH_SIGNING_KEY`, so it needs no new secret (Help uses `HELP_DATA_KEY`).
- `platform/mail`: email for any app (`Mailer`, `SmtpSettings.fromEnv`): the host's one SMTP account (`AUTH_SMTP_*`), used for sign-in links and Secret Santa's letters. `sendAs` changes the display name.
- `platform/llm`: an LLM for any app, asked for by tier and needs, never by vendor (`context.llm("Feature name", Tier.Cheap, Set(Need.Pdfs))` at startup, then `ask` for text or `extract[A]` for a case class that `derives SchemaOf, ReadWriter`). llm4s underneath; `LLM_PROVIDER` (or whichever vendor's key is set) picks the vendor, `LLM_MODEL_CHEAP`/`LLM_MODEL_SMART` override its models (Anthropic: Haiku and Opus). Errors in plain words, each call's tokens logged, and startup stops if the model is known not to read what the feature sends. Adding a vendor is a case in `Llm.Providers` and its llm4s module in Deps.
- Static files: every app's resources share one classpath in the host, so every app keeps its files under its own resource folder (e.g. `resources/distributeddiscussion/`), never `public/`.
- `host/`: the one deployable (`com.billding.host.Main`), listing every app. `sbt release` builds its image (sbt-native-packager) and `fly.toml` runs it; see DEPLOY.md.
- `wiremap/`: the architecture model, checked on every pull request.

## Who can use what

Each app declares `access`:

- `Access.Public`: no sign-in (the auth server itself).
- `Access.Members(groups)`: signed in, and granted the app, one of its groups, or everything.
- `Access.SignedIn`: signed in, no grant needed; the app decides what each person may do (OpenSpaces and its approval list). `SignedInUser.isGranted(request)` tells it whether the person also holds a grant for it, so it can keep some actions to them (DistributedDiscussion: starting a discussion), and `SignedInUser.isAdmin(request)` whether they are a site admin (Secret Santa: starting an exchange, for now).

The host puts every non-public app behind central sign-in, so an app can't forget to.

- People sign in once at `auth.<domain>` (Google, GitHub, or a one-time link emailed to them; locally, any email with `AUTH_DEV_LOGIN=true`, and emailed links go to the log). Each app then gets its own host-only session cookie, so no app sees another's.
- Email links are only sent to someone who may use the app they're signing in to (the page doesn't say which), at most one a minute per address. A link works once, for 15 minutes, in any browser: opened on another device, it signs that device in at the app's front page.
- Access is checked on every request against the `auth.grants` table: `all`, `group:<group>` (e.g. `group:family`) or `app:<name>`. Admins (`AUTH_ADMIN_EMAILS`) can use everything and manage grants at `auth.<domain>/admin`.
- An app can let named exact paths through without sign-in with `publicPaths` (the gate strips any identity headers, and anything else in the app stays gated). Each must be safe for anyone or check something itself: OpenSpaces' and Lines' shell files, List's `POST /shortcut/add`, which accepts only its own Shortcut key.
- An app reads who is signed in with `SignedInUser.email(request)`, and `SignedInUser.githubLogin(request)` when the person has ever signed in with GitHub (accounts are linked by verified email). An app can name a `preferredLogin` to offer first.

### MCP

For one connection across apps, add **https://billdingsoftware.com/mcp** to a Streamable HTTP MCP client and approve access through central sign-in. This grants read access across the apps available to that account, including later grants. For narrower access, connect to an individual endpoint below.

To enable writes, authorize the connection again and select **Add family sayings**, **Save private Help check-ins** and/or **Add to family lists**. All are optional and unchecked. Existing tokens stay read-only, including on refresh. The permissions apply to those actions only and each app still checks account access. Direct connections offer only their own action (Feasts and List both offer **Add to family lists**).

The root advertises each available tool as `<app>_<tool>` through `tools/list`. Ask “What's for lunch at school?” and the agent can call `school_get_lunch_menu` with `{}`. For a recipe, call `feasts_list_recipes` first, then `feasts_get_recipe` with `{"id":"<recipe-id>"}` using an ID from the list. The direct Feasts endpoint uses `get_recipe` with the same arguments.

Each tool includes a description and a JSON input schema with examples. The directory also works as before. Call `list_apps` with `{}` for endpoint URLs, tool names, root names and schemas, then `read_app` with e.g. `{"app":"cbbus","tool":"northbound_timetable"}`.

Use the prefixed tools directly for these workflows. In `list_apps`, the `tools` array describes these operations separately from the legacy `reads` supported by `read_app`.

- `sayings_add_saying` takes `text`, optional child `speaker` and optional `familyId` (required for multiple memberships). The authenticated member is the submitter. There are no edit or delete tools.
- `help_check_in_options` returns the user's groups, words and revision. Ask for a group and word one at a time. Once agreed, pass those choices and revision to `help_record_check_in`. A stale revision cannot be replayed.
- `dance_practice_piece` opens the player paused. `dance_rehearsals_left`, `dance_next_rehearsal` and `dance_next_showing` use the shared schedule. With no piece specified, next rehearsal uses the account's saved choices.
- `cbbus_next_bus` takes `from` and `to`, for example `Rec Center` and `CBMR`. With permission either can be a `latitude,longitude` string. The RTA GTFS stop coordinates support straight-line proximity, without walking routes, automatic phone location or real-time delays. Opening the plan link imports the trip as the current draft in that browser. Named plans stay intact.
- `feasts_prepare_import` checks for a matching source URL and returns an existing recipe or a review link. Confirm paid import in Feasts and review before saving. `feasts_prepare_groceries` takes a recipe ID and prepares the checked ingredients, with a link to the recipe's Add to Groceries button. With `"add": true` and **Add to family lists** it puts them on Groceries as that recipe's, as the button does, so Remove and Undo still work. Without the permission it is still offered and refuses `add`. "Add what we need for tacos" is `feasts_list_recipes`, then `feasts_prepare_groceries` with `{"id":"<recipe-id>","add":true}`.
- `list_lists` names the family's lists. `list_get_items` takes an optional `list` name (default Groceries) and returns the list as the app draws it: sections in store order, rows with `displayText`, `amountText`, `checked`, `note`, `sources` (recipes) and `addedBy`. `list_add_items` (**Add to family lists**) takes `text`, split on commas and new lines like the add bar, or `items` (an array, one item each), an optional `list` name (unknown names list the real ones) and an optional `requestId`. A retry with the same `requestId` adds nothing extra. The authenticated member is the one who added the items, and open List pages refresh.

List's iOS Shortcut is separate from MCP: `POST https://list.family.<domain>/shortcut/add` with `Authorization: Bearer <Shortcut key>` and a JSON body `{"text": "milk and eggs", "list": "Costco"}` (`list` optional, Groceries by default), a form, or plain text (`?list=` then). It answers with a sentence for Siri ("Added milk and eggs to Groceries."). Spoken text splits on commas and "and" except for a few foods such as "mac and cheese"; text with new lines splits on lines and commas only. A key is made in List's Settings, shown once, stored as its SHA-256, replaced by a new one and removed with Turn off key. It can only add items, its owner's List grant is checked on every use, and it allows 30 adds a minute. Failures are logged with stage `list-shortcut`.

The host discovers apps at build time. After a deployment or a change in access, the next `tools/list` reflects the new set. Clients that cache tools may need a refresh or reconnect. The connection URL stays the same.

| App ID | Direct endpoint | Tools available through the root |
|---|---|---|
| cbbus | https://bus.billdingsoftware.com/mcp | Northbound and southbound timetables in Mountain time |
| dance | https://dance.billdingsoftware.com/mcp | Schedule, saved preferences, to-dos and videos |
| distributeddiscussion | https://discuss.billdingsoftware.com/mcp | My discussions and their status |
| feasts | https://feasts.family.billdingsoftware.com/mcp | Family recipes and grocery selections |
| help | https://help.billdingsoftware.com/mcp | My check-ins, cards, document list and excerpts |
| lines | https://lines.billdingsoftware.com/mcp | Play catalog and my scripts |
| list | https://list.family.billdingsoftware.com/mcp | The family's shopping lists and what's on them; adding with Add to family lists |
| openspaces | https://openspaces.billdingsoftware.com/mcp | Schedule, my sessions, topics, activities, talks and projects. OpenSpaces approval still applies. Use openspaces_show_schedule for the live view. Connect directly for writes. |
| santa | https://santa.billdingsoftware.com/mcp | My exchanges, assignments and wish lists |
| sayings | https://sayings.billdingsoftware.com/mcp | My family memberships and their sayings |
| school | https://school.family.billdingsoftware.com/mcp | Lunch menus |
| traffic | https://traffic.billdingsoftware.com/mcp | A 30-second comparison of three ring-road simulations |

The bus and traffic endpoints are public. The rest, including the root, require OAuth bearer tokens. Clients discover `auth.<domain>` from protected resource metadata, register or use a client metadata document, then request authorization with PKCE and the endpoint URL as the resource. Browser cookies do not authorize MCP calls. Each token works only at its own endpoint. The root checks access again per call, passes the caller's verified identity to the app in process, and accepts only explicitly listed operations.

`tools/new-app` generates an `agentReads` entry for the signed-in user's `my_notes` read. Replace it when replacing the starter notes model. The host publishes each declared read on the direct server, in the directory and as a prefixed root tool. Use fixed data or reviewed GET handlers with ownership checks. For a custom server set `servesMcp = true` and declare only its safe, no-argument root reads with `AppRead.native`. Run `sbt host/test platformAuth/test` to check registration and OAuth.

An app can also declare `agentViews` (MCP Apps, SEP-1865) and name one with `AppTool(view = ...)`. The host serves each at `ui://<app>/<name>` from both the app's endpoint and the root, and passes the tool's JSON result to the view as `structuredContent`. Keep a view a shell that loads only from the app's URL. `cbbus_next_bus` uses one: the PWA's own plan row and time wheel (`apps/cbbus/agentview`). Its Save button opens `?plan=…&add=1`, which adds the trip to that device's plan instead of replacing it. A view can't write the PWA's storage directly because it runs on the AI host's sandbox origin.

### Optional location sharing

- In CB Buses, **Use my location** selects the nearest stop by straight-line distance entirely on the device. Manual stop selection still works without GPS.
- For agents, open [Location sharing](https://billdingsoftware.com/auth/location) from the launcher or **Share with agents** in Bus. Choose **Share once**, **Share for 1 hour**, or confirm **Share until I turn it off**. One-hour sharing refreshes every two minutes while this page stays open and visible.
- Ongoing sharing remembers one browser per account across reloads and deployments. It refreshes while CB Buses or the sharing page is visible. Both sites may ask for location permission. The Bus app checks the signed-in browser before requesting GPS and suggests the nearest origin. Switching apps or locking the screen pauses updates. Sign in again if the session expires. Clearing cookies or switching browsers requires opting in again.
- The server saves a device hash, never coordinates, in Postgres. Choosing a new mode replaces the previous device setting.
- Only the latest fix and its accuracy are held in server memory. They expire after ten minutes or at session end, whichever comes first. A restart clears the fix but keeps the ongoing preference. **Stop and clear location** invalidates active updates across devices. An agent may keep results it has already received.
- Authorize the root MCP connection with **Read my latest precise location when I share it** to enable `get_my_location`. This is off by default, independent of write permissions. The agent can use the returned latitude and longitude for `cbbus_next_bus`. The public Bus server cannot retrieve account locations.

Settings are listed in `.env.example`.

## Adding an app

The quick way, for a working app from its first deploy:

```bash
tools/new-app garden "Garden Log" --subdomain garden
```

It writes `apps/garden` (a page behind sign-in where each person keeps a list, saved with
`UserDoc`; installable and usable offline; a test; starter icons drawn by `tools/AppIcons.java`),
adds its line to `build.sbt` and a row here. Then `sbt gardenServer/test`, try it at
`http://garden.localhost:8080` with `sbt ~host/runReload`, make it do what it's for, and push.

What it sets up, by hand:

1. Create `apps/<app>/server` with an object extending `HostedApp`: a name, a subdomain, and its routes.
   Its API uses `Requests` from platform/hosting (`as(stage, request) { email => ... }`, `body[A]`, `refuse(status, why)`, `ok(a)`, `pathId`): replies are `{"error": ...}` for platform/client's `Http`, and failures are logged with their stage.
   Its `routes(context)` reads settings with `context.setting(either)` (a bad one stops startup with a clear log line), gets its tables with `context.database("<schema>")` and an LLM with `context.llm("<feature>")`, and can ask `context.isLocal`.
2. In `build.sbt`: `lazy val <app> = Apps.fullStack("<app>")`. It makes the app's projects from its folder: `shared/` (code both sides share, with zio-http endpoints, ZIO Schema and neotype) if there is one, `client/`, `agentview/` (an MCP Apps view, served as `/agentview.js`) if there is one, `server/`, and `e2e/` if there is one. A server gets ZIO, zio-http, zio-http-mcp, platform/hosting, platform/pwa and platform/db; a client gets Laminar, Animus, Waypoint and platform/client; the server serves the client's bundle as `/client.js`. Anything else goes in its arguments: `serverDependsOn = Seq(platformLlm)` (or `platformMail`), and `serverSettings`, `clientSettings`, `sharedSettings`, `sharedJsSettings` (see Help, Feasts and cb-bus). The host finds every `apps/<app>/server` and its `HostedApp` objects by itself (project/AllApps.scala), and each app gets its own layer in the image.
3. Give it a `title` and `description`: the launcher at the base domain lists it (alphabetically) for everyone allowed in.
4. To make it installable (a Home Screen icon, opening with no signal):
   - Give it a `WebApp` (see `FeastsApp.web`), serve `web.page` for its pages and add `++ web.routes`; its server depends on `platformPwa`.
   - Put `icon.svg` in `src/main/resources/<folder>/`, and the stylesheet in `src/main/tailwind/app.css`: tailwind4s compiles it into `<folder>/app.css` with the classes the client's `tw"…"` uses (Tailwind's theme and utilities; /platform.css stays the base, so no preflight except in OpenSpaces). Write new styles as `tw"…"` (import `com.jamesward.tailwind4s.tw`), checked when the code compiles; hand-written rules stay below the imports. Mind that a word in the code that is also a Tailwind class (`hidden`, `table`, `container`) gets that utility, so don't reuse those names for classes of your own; and make the PNG icons with `node tools/pwa-icons.mjs <that folder> '<icon background color>'`. The page itself comes from the `WebApp` (`web.page`, with its name, colors, manifest and `/client.js`), and `web.routes` serves `client.js` and `app.css`; add an `index.html` there only if the page needs more in its `<head>` (Feasts does).
   - Its client depends on `platformClient`, calls `Pwa.Offline.register()` at startup (with `updates = WhenAsked` on its WebApp; on a 401 from its API, `Pwa.signIn()`), mounts its page with `Page.render(...)` (it replaces the Loading… placeholder in `#root`), and puts `AllApps.link()` in its header.

In production the wildcard certificate already covers `<subdomain>.billdingsoftware.com`; only a
two-level subdomain such as `x.family` needs `fly certs add` (see [DEPLOY.md](DEPLOY.md)).

`apps/feasts` is the fullest example.

## Not shared yet

Copies left on purpose, to fold into the platform when the trigger comes:

- WebSockets: OpenSpaces keeps its own two-way socket (a typed protocol, sign-in tickets for its
  MCP views, its own resync; the reconnect backoff is platform/client's `Reconnect`). Pages that only need to hear about changes use
  `LiveUpdates`; fold OpenSpaces in only if a second app needs a two-way protocol.
- Invite links: Sayings (one-time) and Discuss (reusable) each have their own. Extract when a third
  app needs invites.
- Database pools: one per app. One for the whole host would need `SET search_path` per checkout;
  weigh cross-app contention first.

## Common commands

```bash
sbt test                          # every app's tests (the JS bundles they serve are built, and cached, on the way)
sbt ~host/runReload               # every app: http://openspaces.localhost:8080, http://sayings.localhost:8080, http://discuss.localhost:8080, http://auth.localhost:8080
sbt release                       # the production image (optimized bundles); tools/deploy.sh ships it
```

Production (Fly.io + Neon, one machine for every app): [DEPLOY.md](DEPLOY.md).

Secrets and personal data never go in git: they live in each app's `.env` locally and in Fly secrets in production.
