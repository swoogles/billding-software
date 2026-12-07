# billding-software

All of Bill's small apps in one sbt build, so a fix or upgrade reaches every app at once.

| App | Path | Status |
|---|---|---|
| OpenSpaces | `apps/openspaces` | `openspaces.<domain>`. Moved in from swoogles/OpenSpaces; its own docs live in that folder |
| Family hello | `apps/familyhello` | `hello.family.<domain>`, family only. A placeholder, and the smallest example of an app |
| Sign-in | `platform/auth` | `auth.<domain>`: central sign-in, and `/admin` to manage who can use what |

## Layout

- `project/Deps.scala`: every library and Scala version. Bump versions here, nowhere else.
- `build.sbt`: every app's subprojects. Subproject ids carry the app's name as a prefix (`openspacesServer`, `openspacesClient`, ...).
- `apps/<app>/`: one folder per app, with its docs, its local `.env` (gitignored), and its subprojects.
- `platform/hosting`: the `HostedApp` contract and the host that picks an app by the request's `Host` header.
- `platform/auth`: central sign-in (the auth server, grants, and the gate in front of members-only apps).
- `platform/db`: the shared Postgres pool; each app migrates its own schema from `classpath:db/<schema>`.
- `host/`: the one deployable (`com.billding.host.Main`), listing every app. `Dockerfile` and `fly.toml` build and run it.
- `wiremap/`: the architecture model, checked on every pull request.

## Who can use what

Each app declares `access`: `Access.Public` (it handles sign-in itself, or needs none) or `Access.Members(groups)`. The host puts every members-only app behind central sign-in, so an app can't forget to.

- People sign in once at `auth.<domain>` (Google or GitHub; locally, any email with `AUTH_DEV_LOGIN=true`). Each app then gets its own host-only session cookie, so no app sees another's.
- Access is checked on every request against the `auth.grants` table: `all`, `group:<group>` (e.g. `group:family`) or `app:<name>`. Admins (`AUTH_ADMIN_EMAILS`) can use everything and manage grants at `auth.<domain>/admin`.
- A members-only app reads who is signed in with `SignedInUser.email(request)`.

### MCP

A members-only app can serve an MCP server at `/mcp` by setting `servesMcp = true` (see `apps/familyhello/.../FamilyHelloMcp.scala`). The app's MCP code has no auth of its own:

- MCP clients (Claude and the like) discover `auth.<domain>` from the app's `/.well-known/oauth-protected-resource`, register or use a client metadata document, and send the person through sign-in and a consent page.
- Tokens are bound to that one app's `/mcp`: the gate rejects them anywhere else. It also checks the person's grants on every call and every refresh, so revoking access cuts off their assistants too.
- `/mcp` accepts only bearer tokens, never the browser's cookie.

Settings are listed in `.env.example`.

## Adding an app

1. Create `apps/<app>/server` with an object extending `HostedApp`: a name, a subdomain, and its routes.
2. Add its subproject to `build.sbt` (depending on `platformHosting`), add it to the `host` project's `dependsOn` and to `root`'s aggregate.
3. Add it to the `apps` list in `host/src/main/scala/com/billding/host/Main.scala`.

`apps/familyhello` is the template.

## Common commands

```bash
sbt test                          # every app's tests (builds the JS bundles the E2E suite needs)
sbt ~host/runReload               # every app: http://openspaces.localhost:8080, http://hello.family.localhost:8080, http://auth.localhost:8080
sbt ~openspacesServer/runReload   # OpenSpaces alone, on any hostname (with Caddy and ngrok, as before)
sbt stage                         # production build of the deployable
```

Secrets and personal data never go in git: they live in each app's `.env` locally and in Fly secrets in production.
