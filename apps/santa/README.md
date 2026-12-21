# Secret Santa

Gift exchanges at `santa.<domain>`. An organizer lists the people (name, email, household), and
once a year draws names: nobody gets someone from their own household, and each giver is emailed
their person in one of Santa's letters. The draw is kept, so through the season everyone can:

- see whom they're buying for, and that person's wish list (or that there isn't one yet);
- write their own wish list, which only their Santa sees. It shows as their Santa sees it, links
  tappable, with Edit for changes; saving an unchanged list does nothing, and a real change asks
  first. Their Santa is emailed when it first appears and when it changes (at most once an hour);
- tick "I bought it" (after a confirmation, since everyone's board shows it).

Links in a wish list are tappable, with the words around them kept.

Each year runs from the day names are drawn to the end of Christmas Day (Mountain time), shown at the top of the exchange; after that the year moves to "Past years" and closes to wishes, purchases and reminders. Someone signed in under an address that isn't in this year's draw is told so, not "not drawn yet"; the organizer's "Change someone's email" moves a person, draw and wishes included, to the address they sign in with (the People box won't drop anyone already drawn).

The organizer can also fill in anyone's wish list for them ("Add their wish list" on the organizer page), for lists posted somewhere else such as a group chat; their Santa sees it and is told just as if they'd saved it themselves.

Everyone in the exchange sees this year's progress board on their home page, read only: each person's name, and whether their letter went out, their wish list is in, and they've bought. No addresses, no wish lists, no pairings.

The organizer sees, per person, whether their letter went out, whether they've written a wish
list, and whether they've bought, and can remind everyone who is behind (not twice in a day). The
organizer never sees who has whom, even when they're in the exchange themselves. A practice draw
shows pairs and a sample letter, and is thrown away; the real draw is drawn fresh, needs the
exchange's name typed to confirm, and happens once per year.

Anyone signed in with an email in an exchange can open it (email sign-in links work for them; no
grant needed). Starting an exchange is for the site's admins only, for now. Everything is
in the `secret_santa` schema, and every query is scoped to the signed-in person.

| Folder | What |
|---|---|
| `shared/` | What the page and server send each other |
| `client/` | The page (Laminar, platform/client's AppBar and Http, /platform.css) |
| `server/` | `SantaApp`, `SantaStore` (all SQL), `Draw`, `Letters`, `Sender` (the paced letters) |
| `e2e/` | Playwright through the real routes: `sbt santaE2e/test` |

Letters go out one at a time, `SANTA_SEND_SPACING_SECONDS` apart (120-180 by default), from the
host's SMTP account (`AUTH_SMTP_*`, platform/mail). The sender works from the database, so a
restart mid-batch carries on; a letter that fails five times is left, and shows as "Letter
waiting" to the organizer.

## Moving the family's exchanges in

The old scripts read `name,email,family` files. Those lines paste straight into an exchange's
People box (the third column is the household):

1. At https://santa.billdingsoftware.com, "Start a gift exchange" (e.g. "Crested Butte adults").
2. Paste that group's lines into People and Save. A bad line is named and nothing is saved until
   it's fixed.
3. Repeat for each group. Don't draw until next season: drawing emails everyone.

The participant files stay on your machine; nothing about them goes in git.

## Working on it

`sbt ~host/runReload`, then http://santa.localhost:8080 (dev sign-in; letters go to the log).
`sbt santaServer/test santaE2e/test` need the local Postgres (localhost:5432, as you, or
`TEST_DB_USER`/`TEST_DB_PASSWORD`; platform/testkit's `TestDatabase`); each run makes and drops its own database, and
they're skipped if there's no Postgres. No test sends email.
