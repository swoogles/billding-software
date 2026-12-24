Can we build an app for open spaces organization?

---

OpenSpaces runs inside the billding-software host at `openspaces.<domain>`. To run it locally, from
the repo root: `sbt ~host/runReload`, then open http://openspaces.localhost:8080. Production
deployment is the whole repo's: see [DEPLOY.md](../../DEPLOY.md).

### Known follow-ups (no rush)

- **Phone download size:** the production client JS is about 15 MB.
- **`/ticket` status code:** it answers a bad token with 500 instead of 401.
- **Scala.js pins in `build.sbt`:** the client stays on ZIO 2.1.23 (newer versions break the first
  sync) and the optimized build skips the IR checker (zio-http 3.12 issue). Each has a note on when
  to undo it.
- **Going back to Heroku:** [ROLLBACK-HEROKU.md](ROLLBACK-HEROKU.md) describes the standalone app,
  before the move into billding-software, and is out of date.

### Two versions share the event

The Blood version changes the same tables, so what this server keeps in memory can be out of date. `db/Board.scala` handles it:

- Triggers count changes to each part of the event in `openspaces.changes` (`V28__changes.sql`). While a page is open, the server
  looks every 3 seconds, loads again whatever moved, and tells the pages. MCP tools and the auto-scheduler look before they start.
- Every change first takes one lock in the database, catches up, then decides. So two people can't both get one room at one time,
  whichever version they use. Anything new that writes to these tables has to take it too: the migration says how.
- With no page open here, MCP webhook subscribers hear of the Blood version's changes at the next activity, not right away.

### MCP server (read-only)

`/mcp` serves an MCP server ([zio-http-mcp](https://github.com/jamesward/zio-http-mcp)) so an
assistant can answer questions about the event. Its tools are `my_schedule` (what the token's
owner facilitates, is interested in, and has joined), `find_topics`, `list_topics`, `get_schedule`,
`list_activities`, `list_lightning_talks` and `list_hackathon_projects`; none of them change data.
Code: `server/src/main/scala/co/wtf/openspaces/mcp/OpenSpacesMcp.scala`.

`show_schedule` is also an [MCP Apps](https://github.com/modelcontextprotocol/ext-apps) view: hosts
that render views (Claude, ChatGPT) show the schedule with the web app's own components and
`app.css` (`agentview/`, which reuses `client`'s `LinearScheduleView`); others get a Markdown
schedule with a link to the web app. The view is read-only, and live: it follows the app's WebSocket
with a ticket from the app-only `live_ticket` tool, like the web app does.

Admins also get `set_chaos` (schedule, full or hackathon chaos on or off), to watch it all react.
Every `/api/admin/*` endpoint requires an admin's GitHub token (`auth/AdminGuard.scala`).

It also serves MCP events (the `io.modelcontextprotocol/events` extension: poll, push, and webhooks
for signed-in callers, kept in memory for up to an hour between refreshes, ChatGPT's dialect included):
`topic.schedule_changed` (filterable by topic ids), `topic.proposed` and `activity.created`,
emitted from the same updates the WebSocket broadcasts (`mcp/ScheduleEvents.scala`).

Sign-in is OAuth 2.1 (the MCP authorization spec): the app is its own authorization server, with
GitHub as the login (`mcp/oauth/`), so claude.ai and ChatGPT custom connectors just need the URL
`https://openspaces.fly.dev/mcp`. Only approved users and admins get in. Tokens are signed with
`MCP_TOKEN_SECRET`, not stored. A GitHub token also works as a bearer token, e.g. for Claude Code
(a fine-grained personal access token with no permissions is enough):

```bash
claude mcp add --transport http openspaces https://openspaces.fly.dev/mcp --header "Authorization: Bearer $GITHUB_TOKEN"
```

---

Desirable Characteristics of the stickies

- Common, physical location for people to meet/discuss topics
- No training required for people to write an idea and throw it on the board

---

# Characteristics of the site

- Automatically synced for everyone
- Track interest in a topic
  - Highlight an overbooked time slot
- Automatically find a spot

---

# Don't make a digital version of stickies, unless it serves the UX

---

## Main Menu
- Submit a topic
- View topics
  - Express interest
  - Slot them in
- View schedule

---

#### Technical junk

Websockets client-side
https://laminext.dev/v/0.17.x/websocket

zio-http
https://github.com/zio/zio-http/tree/main/zio-http-example/src/main/scala/example

---

## Who are you?
- Name
  - Totally insecure, but should be saved to browser


## Submit a topic
- Form
  - Topic

## Schedule a topic
- Topic title needs to be visible
- Can we show rooms and time slots simultaneously, while remaining phone-friendly?

## Schedule a slot?
- Worth having this perspective, or can we use topic-based scheduling only?

## View Topics
- Highlight/filter based on whether or not you have expressed (dis)interest
- Live updates
  - This is an "optimization" that I consider critical to this being useful

## View Schedule
- Quick view of the days topics by default
  - This feels like one of the most important views
- Lock days that are too far in the future?
- Show intensity of interest visually
    - Could just be a count
  - Probably not color based, as that can be hard to see for some people

  ### Edit Schedule
  - Not sure if this is a distinct area, or a version of the View Schedule
  - 
