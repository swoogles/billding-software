# billding-software

All of Bill's small apps in one sbt build, so a fix or upgrade reaches every app at once.

| App | Path | Status |
|---|---|---|
| OpenSpaces | `apps/openspaces` | Moved in from swoogles/OpenSpaces; its own docs live in that folder |

## Layout

- `project/Deps.scala`: every library and Scala version. Bump versions here, nowhere else.
- `build.sbt`: every app's subprojects. Subproject ids carry the app's name as a prefix (`openspacesServer`, `openspacesClient`, ...).
- `apps/<app>/`: one folder per app, with its docs, its local `.env` (gitignored), and its subprojects.
- `Dockerfile`, `fly.toml`: the one deployable. Today it runs the OpenSpaces server.
- `wiremap/`: the architecture model, checked on every pull request.

## Common commands

```bash
sbt test                          # every app's tests (builds the JS bundles the E2E suite needs)
sbt ~openspacesServer/runReload   # OpenSpaces dev server
sbt stage                         # production build of the deployable
```

Secrets and personal data never go in git: they live in each app's `.env` locally and in Fly secrets in production.
