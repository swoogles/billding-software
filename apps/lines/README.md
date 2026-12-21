# Learn your lines

At `lines.<domain>`: memorize a part. Pick a play and your character, then practice with your
lines shown

- whole, highlighted;
- blank, with everyone else's lines as cues;
- as the first word of each sentence;
- as the first letter of each word (keeping the punctuation, which carries the rhythm).

Tap any hidden word to see it. « ‹ › » at the bottom (or the arrow keys) hop to your previous or next line, or ten at a time; in "My lines blank" they bring your cue into view and read it aloud, as the old site did. Narrow the script to a span of scenes, or have the browser read the
other parts aloud (Web Speech): it stops at each of your speeches until you tap "Said it: go on".
Where you are is in the address (`?play=hamlet&as=HAMLET&view=first-letters&from=12&to=12`), so a
setup can be bookmarked or shared.

The plays are open to anyone and kept offline with the app. Signed in, you can add your own
scripts; each is visible only to whoever added it (the `lines` schema).

The revival of memorizemylines.com (swoogles/PublicDomainScripts, a Hugo site with 28 MB of
pre-generated pages per play and character). Here every view is drawn in the browser from one plain
script per play, and Hugo, jQuery and the generated pages are gone. The domain itself has lapsed
and is registered to someone else.

| Folder | What |
|---|---|
| `shared/` | `Script`: the script format and its parser; `Practice`: the views; `Plays`: the list |
| `client/` | The page: library, practice, reading aloud |
| `server/` | `LinesApp` and `ScriptStore`; the plays are `resources/lines/plays/*.txt` |
| `tools/mit-shakespeare.py` | How the plays were made from shakespeare.mit.edu's "Entire play" pages |
| `e2e/` | Playwright through the real routes: `sbt linesE2e/test` |

## The script format

```
# Hamlet
## ACT I
### SCENE I. Elsinore. A platform before the castle.
(Enter BERNARDO and FRANCISCO)

BERNARDO: Who's there?

FRANCISCO: For this relief much thanks: 'tis bitter cold,
And I am sick at heart.

CORNELIUS & VOLTIMAND: In that and all things will we show our duty.
```

A speech starts with the speaker's name in capitals and a colon; its other lines follow until a
blank line or the next speaker. `&` joins speakers who say a line together. A line in
(parentheses) or [brackets] is a stage direction.

## Access

`Access.SignedIn`, with the page, its files and the plays listed as `publicPaths`, so the gate
serves them to anyone. Only `/api/mine` needs signing in.

## Not carried over

- A modern play in the old repo's `playScripts/` (not public domain) stays out of this public
  repo. Its owner can add it as their own script.
- The Gutenberg texts (The Importance of Being Earnest, and another) were never published by the
  old site; adding one is a converter for Gutenberg's HTML plus a line in `Plays.all`.

## Working on it

`sbt ~host/runReload`, then http://lines.localhost:8080. `sbt linesSharedJVM/test linesServer/test
linesE2e/test`; the last two use the local Postgres (see platform/testkit's `TestDatabase`).
