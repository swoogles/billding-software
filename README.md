# billding-software

All of Bill's small apps in one sbt build, so a fix or upgrade reaches every app at once.

| App | Path | Status |
|---|---|---|
| OpenSpaces | `apps/openspaces` | `openspaces.<domain>`. Moved in from swoogles/OpenSpaces; its own docs live in that folder |
| Family hello | `apps/familyhello` | `hello.family.<domain>`. A placeholder, and the smallest example of an app |

## Layout

- `project/Deps.scala`: every library and Scala version. Bump versions here, nowhere else.
- `build.sbt`: every app's subprojects. Subproject ids carry the app's name as a prefix (`openspacesServer`, `openspacesClient`, ...).
- `apps/<app>/`: one folder per app, with its docs, its local `.env` (gitignored), and its subprojects.
- `platform/hosting`: the `HostedApp` contract and the host that picks an app by the request's `Host` header.
- `host/`: the one deployable (`com.billding.host.Main`), listing every app. `Dockerfile` and `fly.toml` build and run it.
- `wiremap/`: the architecture model, checked on every pull request.

## Adding an app

1. Create `apps/<app>/server` with an object extending `HostedApp`: a name, a subdomain, and its routes.
2. Add its subproject to `build.sbt` (depending on `platformHosting`), add it to the `host` project's `dependsOn` and to `root`'s aggregate.
3. Add it to the `apps` list in `host/src/main/scala/com/billding/host/Main.scala`.

`apps/familyhello` is the template.

## Common commands

```bash
sbt test                          # every app's tests (builds the JS bundles the E2E suite needs)
sbt ~host/runReload               # every app: http://openspaces.localhost:8080, http://hello.family.localhost:8080
sbt ~openspacesServer/runReload   # OpenSpaces alone, on any hostname (with Caddy and ngrok, as before)
sbt stage                         # production build of the deployable
```

Secrets and personal data never go in git: they live in each app's `.env` locally and in Fly secrets in production.
