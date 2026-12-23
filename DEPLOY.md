# Deploying billding-software (Fly.io + Neon)

Production is **one always-on Fly.io machine** (app `billding-software`, region `sjc`) serving every
app by subdomain of `billdingsoftware.com`, with a **Neon** Postgres database next to it
(AWS US West 2). Each app keeps its tables in its own schema of that one database.

| Piece | Where |
|---|---|
| Fly app | `billding-software`, one machine, 1 GB, shared CPU (`fly.toml`) |
| Videos (Dance), photos (Sayings) and recordings (DistributedDiscussion) | The private Tigris bucket (`fly storage create`), under `dance/`, `sayings/` and `discuss/` |
| Backup | Fly volume `dd_audio` (1 GB), mounted at `/data`: Sayings' photos and DistributedDiscussion's recordings from before they moved to the bucket in December 2026 |
| Database | Neon project `my-first-project`, branch `production`, database `billding` (direct, not pooled) |
| TLS | Fly certificates for `*.billdingsoftware.com`, the apex, and each two-level name such as `feasts.family.` (a wildcard covers one level only) |
| DNS | Netlify DNS (team EvolveCoworking, where the domain is also registered): apex and `*` A/AAAA records to the Fly app, and `_acme-challenge` CNAME to Fly for the wildcard certificate. Nothing is served from Netlify any more |
| Sign-in | Google OAuth client and GitHub OAuth app "Billding Software", both calling back to `https://auth.billdingsoftware.com/callback/{google,github}` |

**Why exactly one machine:** OpenSpaces' WebSocket sessions and scheduler and sign-in state
live in the process's memory, and a Fly volume attaches to a
single machine. `fly.toml` turns auto-stop off; never scale past one machine.

Fly's health check calls `/__health`, which the host answers on any hostname before routing.

## Deploying a change

**Push to `main`.** The Fly app is linked to the GitHub repo (Fly dashboard, the app, its GitHub
setting, deploy on push), so Fly builds the `Dockerfile` at the repo root on its own builder
(Depot) and deploys it, rolling only once the health check passes. The commit shows a check and
a GitHub Deployment with the result. Nothing in the repo runs the deploy: no GitHub Actions.

The `Dockerfile` runs sbt with the same settings as a local release (`FullOptStage` bundles, the
host staged by sbt-native-packager) on a JRE with ffmpeg. Depot keeps the image layers and sbt's
caches (dependencies, sbt 2's task cache, `target/`) for the Fly org, not on one machine, so a push
that changes one app rebuilds only that app: about a minute. The image keeps third-party jars
and our own `com.billding.*` jars in separate layers, so a deploy pushes ~16 MB, not ~170 MB. A cold build (new dependencies, or
Depot's cache evicted) takes about five.

Fly's builder has **3 GB of memory** in all, and OpenSpaces' optimized bundle needs nearly all of
it. The Dockerfile caps sbt's heap at 2.2 GB and sets `SCALAJS_LOW_MEMORY`, which makes the
Scala.js optimizer run on one thread (`project/BuildDefaults.scala`), and `FLY_IMAGE_BUILD`, which
picks the optimized bundles and links them one at a time (`project/HostImage.scala`).
Asking for more memory than that leaves the JVM swapping, which looks like a build hung in
"Full optimizing". If a bundle outgrows it, that's where a build will stall.

**By hand**, with `main` committed and Docker running:

```bash
tools/deploy.sh
```

It runs `sbt release` locally (the same image, built by sbt-native-packager, with each app's jars
in their own layer) and pushes it to Fly: the way to ship without a push, or if Fly's builder is
having trouble.

Every schema migrates on startup. Watch it come up with `fly logs`: a bad setting stops startup
with a log line naming the variable (`stage=host-config`, `auth-config`, `dd-config`).

Roll back with `fly releases` and `fly deploy --image <image of a good release>`.

## Settings

Non-secret settings are in `fly.toml` under `[env]`: `PORT`, `BASE_DOMAIN`, `DD_AUDIO_DIR`, `SAYINGS_DIR`.
Everything else is a Fly secret, kept locally in `deploy.secrets.env` at the repo root
(gitignored, never in the image) and loaded with:

```bash
grep -E '^[A-Z_]+=.+' deploy.secrets.env | fly secrets import
```

| Secret | What |
|---|---|
| `DATABASE_URL` | Neon direct connection string for the `billding` database: `neon connection-string production --database-name billding --role-name neondb_owner` |
| `AUTH_SIGNING_KEY` | `openssl rand -base64 32`. Changing it signs everyone out, and turns off List's shopping heads-up for everyone (its push keys are sealed with a key derived from it; new ones are made and people turn it on again) |
| `AUTH_ADMIN_EMAILS` | Comma-separated. Admins use every app and manage grants at `https://auth.billdingsoftware.com/admin` |
| `AUTH_GOOGLE_CLIENT_ID`, `AUTH_GOOGLE_CLIENT_SECRET` | Google Cloud console, Google Auth Platform, Clients: the "Billding Software" web client |
| `AUTH_GITHUB_CLIENT_ID`, `AUTH_GITHUB_CLIENT_SECRET` | GitHub, Settings, Developer settings, OAuth Apps, "Billding Software" |
| `AUTH_SMTP_USER`, `AUTH_SMTP_PASSWORD` | The Google Workspace account that sends sign-in links and Secret Santa's letters, and an app password for it (https://myaccount.google.com/apppasswords). Without them Secret Santa can't draw names. Links only go to admins, grant holders, people who have signed in before with Google or GitHub, and people an app vouches for (Secret Santa members, holders of a live DistributedDiscussion or Sayings invite); anyone else gets the same page and no email, so bots can't use the form to send mail from this account |
| `SANTA_SEND_SPACING_SECONDS` | Optional: seconds between Secret Santa's assignment letters, `120-180` by default (as the old script, so a batch doesn't look like spam) |
| `ANTHROPIC_API_KEY` | Optional: turns on the LLM features, Family Feasts' recipe import (photos and links) and School's lunch menus, on Claude (Haiku unless `LLM_MODEL_CHEAP` says otherwise). Claude Console (platform.claude.com), API keys, "Family Feasts". Without it the apps work and those features say they aren't set up |
| `LLM_PROVIDER`, `LLM_MODEL_CHEAP`, `LLM_MODEL_SMART` | Optional, not secrets: which LLM vendor (`anthropic`; unset means whichever vendor's key is set) and which model each tier uses. Unset, the vendor's defaults apply. An unknown vendor, or a model known not to read pictures or PDFs, stops startup |
| `HELP_DATA_KEY` | Help requires a unique base64-encoded 32-byte key per environment. Keep a secure backup separate from the database. Replacing it without migrating the data makes existing records unreadable. See [Help setup](apps/help/README.md). |
| OpenSpaces' Slack settings | Optional: `SLACK_BOT_TOKEN` and `APP_BASE_URL=https://openspaces.billdingsoftware.com` turn Slack on; see `apps/openspaces/SLACK_SETUP_GUIDE.md` |

At least one sign-in method (Google, GitHub or email) must be configured, or the host refuses to start.

## Setting it up from nothing

What was done once, in order, should it need redoing:

1. `fly apps create billding-software`, then `fly volumes create dd_audio --size 1 --region sjc`.
2. `fly ips allocate-v4 --shared` and `fly ips allocate-v6`.
3. Neon: create the `billding` database on the production branch (owner `neondb_owner`), and put its
   direct connection string in `deploy.secrets.env`.
4. Create the Google OAuth client (type "Web application", authorized redirect URI
   `https://auth.billdingsoftware.com/callback/google`) and the GitHub OAuth app (callback URL
   `https://auth.billdingsoftware.com/callback/github`). Put both ids and secrets in `deploy.secrets.env`.
5. Fill in the rest of `deploy.secrets.env` (see Settings), import it, and deploy.
6. In Netlify DNS, add `A` and `AAAA` records for the apex (`@`) and for `*` with the app's
   addresses (`fly ips list`), and the `_acme-challenge` CNAME that `fly certs add "*.billdingsoftware.com"`
   prints. Leave the MX records and the `OSSRH-66331` TXT record (Maven Central verification) as they are.
7. `fly certs add billdingsoftware.com`, `fly certs add "*.billdingsoftware.com"`, and one for each
   two-level name such as `feasts.family.billdingsoftware.com`. `fly certs list` shows their status.
8. Deploy on push: in the Fly dashboard, open the `billding-software` app, link it to the GitHub
   repo `swoogles/billding-software` (installing Fly's GitHub app for that repo when asked), with
   branch `main` and deploy on push turned on. The next push to `main` deploys.

**A new app at `<name>.billdingsoftware.com` needs no DNS or certificate step:** the wildcard covers
it. Only a two-level subdomain (`<name>.family.…`) needs its own `fly certs add`. The apex serves the
launcher (every app the signed-in person may open); `www.` redirects there.

## After a deploy: smoke test

- `https://auth.billdingsoftware.com`: sign in with Google, with GitHub, and by email link.
- As an admin, grant family members `group:family` at `/admin`; they should then reach
  `https://feasts.family.billdingsoftware.com`.
- `https://discuss.billdingsoftware.com`: start a discussion, share the invite, join it from a phone as
  someone else, record, and play back the episode draft.
- `https://santa.billdingsoftware.com`: opens signed in; anyone granted (or in the family group) sees "Start a gift exchange". Don't draw names to test it: that emails real people.
- `https://lines.billdingsoftware.com`: opens without signing in; pick Hamlet and HAMLET, try First letters. "Sign in" there leads to adding your own scripts.
- `https://openspaces.billdingsoftware.com`: sign in (GitHub first), and connect Claude to
  `https://openspaces.billdingsoftware.com/mcp` as a custom connector.

## Operating

- Logs: `fly logs`. Structured lines carry `stage` and `app` annotations.
- Shell: `fly ssh console`. Recordings from before December 2026 are under `/data/distributed-discussion/audio`.
- The volume has Fly's daily snapshots (`fly volumes snapshots list dd_audio`).
- The database: Neon console, or `psql` with the connection string; each app's tables are in its own
  schema (`public` for OpenSpaces, `auth`, `distributed_discussion`).
