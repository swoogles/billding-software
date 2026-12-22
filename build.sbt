// One build for every app. What every project gets is in project/BuildDefaults.scala (applied
// automatically); the kinds of project an app is made of are in project/Apps.scala; library
// versions are in project/Deps.scala; the production image is project/HostImage.scala.
// Each app lives in apps/<app>/, and its projects' names come from their folders.

// Here rather than in BuildDefaults: sbt 2 warns about every project unless build.sbt sets it.
ThisBuild / scalaVersion := Deps.scala

// ---------------------------------------------------------------------------------------------
// Platform: code every app shares (platform/)
// ---------------------------------------------------------------------------------------------

// What every app does to text, in the browser and on the server: tidying what people type,
// phrases ("3 items", "a, b and c"), links in free text, searching, minutes and seconds.
lazy val platformText = Apps.sharedLibrary("text", file("platform/text"))

// The HostedApp contract and the host that serves every app by subdomain.
lazy val platformHosting = (project in file("platform/hosting"))
  .dependsOn(platformText.jvm)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging))

// The shared Postgres database: a connection pool and per-app schema migrations.
lazy val platformDb = (project in file("platform/db"))
  .dependsOn(platformHosting)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.postgres, Deps.hikari, Deps.flyway, Deps.flywayPostgres, Deps.magnum))

// An LLM for any app, by tier (cheap or smart) rather than by vendor: llm4s underneath, the
// provider and models from the environment (LLM_PROVIDER, LLM_MODEL_*), with logging.
lazy val platformLlm = (project in file("platform/llm"))
  .dependsOn(platformHosting)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.llm4sCore, Deps.llm4sAnthropic, Deps.llm4sSchema))

// Installable apps: each app's manifest, offline service worker and icons, from a few facts.
lazy val platformPwa = (project in file("platform/pwa"))
  .dependsOn(platformText.jvm)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp))

// The browser half every app's client shares: service worker registration, the All apps link.
lazy val platformClient = (project in file("platform/client"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(platformText.js)
  .settings(
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

// Web Push for any app: payload-free VAPID pushes to the big browser push services, keys and
// subscriptions sealed in a Vault (platform/client's Push is the browser half).
lazy val platformPush = (project in file("platform/push"))
  .dependsOn(platformDb, platformTestkit % Test)
  .settings(libraryDependencies ++= Seq(Deps.zio))

// Email for any app (one SMTP account, AUTH_SMTP_*): sign-in links, Secret Santa's letters.
lazy val platformMail = (project in file("platform/mail"))
  .dependsOn(platformText.jvm)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.angusMail))

// Units, amounts and ingredient lines the way a cookbook writes them, in the browser and on the
// server: Feasts' recipes and List's shopping lists read them alike.
lazy val platformCookbook = Apps.sharedLibrary("cookbook", file("platform/cookbook")).dependsOn(platformText)

// Central sign-in: the auth server (auth.<domain>), grants, and the gate for members-only apps.
lazy val platformAuth = (project in file("platform/auth"))
  .dependsOn(platformHosting, platformDb, platformPwa, platformMail, platformTestkit % Test)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioHttpTestkit % Test, Deps.zioHttpMcp, Deps.zioSchemaDerivation))

// What every app's tests share: calling its routes as someone, a throwaway Postgres database
// (TestDatabase), its real server on a free port, and Chromium for its browser tests (Playwright
// comes from `Apps.e2e`).
lazy val platformTestkit = (project in file("platform/testkit"))
  .dependsOn(platformHosting, platformDb)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioTest, Deps.playwright % Provided))

// ---------------------------------------------------------------------------------------------
// The apps (apps/<app>/). Apps.fullStack makes each one's projects from its folder: shared/,
// client/, agentview/, server/ and e2e/ (see project/Apps.scala). Below is only what's particular
// to each app.
// ---------------------------------------------------------------------------------------------

// OpenSpaces: unconference topics, votes and the schedule, with its schedule as an MCP Apps view.
lazy val openspaces = Apps.fullStack("openspaces",
  clientSettings = Seq(libraryDependencies += Deps.laminextWs),
  serverSettings = Seq(libraryDependencies ++= Seq(Deps.zioDirect, Deps.magnum)),
)

// DistributedDiscussion: asynchronous podcasting.
lazy val distributeddiscussion = Apps.fullStack("distributeddiscussion",
  serverSettings = Seq(libraryDependencies += Deps.magnum),
)

// Sayings: the family's notebook of things our daughter says.
lazy val sayings = Apps.fullStack("sayings")

// Family Feasts: the family's recipes; Claude reads recipes from links and photos. Its server puts a
// recipe's groceries on List's Groceries in-process.
lazy val feasts = Apps.fullStack("feasts",
  sharedDependsOn = Seq(platformCookbook),
  serverDependsOn = Seq(platformLlm),
  serverDependsOnApps = Seq(list),
  serverSettings = Seq(libraryDependencies += Deps.jsoup),
)

// School: what's for lunch, which Claude reads from the district's monthly menu PDF.
lazy val school = Apps.fullStack("school", serverDependsOn = Seq(platformLlm))

// cb-bus: the unofficial Crested Butte RTA bus schedule and trip planner, all in the browser from
// a bundled timetable and usable offline; MCP reads the same timetable on the server.
lazy val cbbus = Apps.fullStack("cbbus",
  // java.time in the browser, with the time zone database (it runs on Mountain Time).
  sharedJsSettings = Seq(libraryDependencies ++= Seq(Deps.javaTimeJs, Deps.javaTimeJsTzdb)),
  // Everything the page loads, kept for opening with no signal (project/CbBus.scala).
  serverSettings = Seq(Compile / sourceGenerators += CbBus.offlineFiles.taskValue),
)

// Embouteillage: a traffic simulator, all in the browser; the server compares ring-road
// simulations for MCP with the same simulator (shared/).
lazy val traffic = Apps.fullStack("traffic",
  sharedSettings = Seq(libraryDependencies += Deps.squants),
  clientSettings = Seq(libraryDependencies += Deps.scalatest % Test),
)

// Secret Santa: gift exchanges that draw names, email each giver their person, and keep the
// year's draw for wish lists and gift tracking.
lazy val santa = Apps.fullStack("santa", serverDependsOn = Seq(platformMail))

// Learn your lines: memorizing a part, the revival of memorizemylines.com.
lazy val lines = Apps.fullStack("lines")

// Move the Butte: the show's countdown, schedule, videos and to-dos.
lazy val dance = Apps.fullStack("dance", serverDependsOn = Seq(platformPush))

// Help: private check-ins, with PDF highlights.
lazy val help = Apps.fullStack("help", serverDependsOn = Seq(platformPush), serverSettings = Seq(libraryDependencies += Deps.pdfbox))

// List: the family's shopping lists, Groceries from Feasts and everything else by hand. Its server
// reads ingredient lines the way Feasts does (platformCookbook) and adds up quantities with squants.
lazy val list = Apps.fullStack("list",
  serverDependsOn = Seq(platformCookbook.jvm, platformPush),
  serverSettings = Seq(libraryDependencies += Deps.squants),
)

// TRMNL: our own server for the TRMNL e-ink display. It draws its screens from the other family
// apps in-process (read only), with Java2D and the Liberation Sans font that ships inside PDFBox.
lazy val trmnl = Apps.fullStack("trmnl",
  serverDependsOnApps = Seq(list, feasts, cbbus, school, dance, sayings),
  serverSettings = Seq(libraryDependencies ++= Seq(Deps.pdfbox, Deps.ical4j)),
)

// ---------------------------------------------------------------------------------------------
// The host (host/): the one deployable, serving every app at its own subdomain
// ---------------------------------------------------------------------------------------------

lazy val host = (project in file("host"))
  .enablePlugins(HostImage)
  // Every apps/<app>/server, and their HostedApp objects as AllApps.list (project/AllApps.scala).
  .dependsOn(platformAuth)
  // TestDatabase, for the MCP chains that cross apps (feasts_prepare_groceries onto List's Groceries).
  .dependsOn(platformTestkit % Test)
  .dependsOn(AllApps.servers(file("."))*)
  .settings(
    Compile / sourceGenerators += AllApps.generate.taskValue,
    Compile / mainClass := Some("com.billding.host.Main"),
    // Forked, so `run / envVars` below applies to `sbt host/run` too, not only to runReload.
    run / fork := true,
    // The repo's own .env (host and auth settings), then every app's apps/<app>/.env, merged.
    // Locally the apps are at http://<subdomain>.localhost:8080.
    run / envVars := {
      val log  = streams.value.log
      val root = baseDirectory.value.getParentFile
      val apps = (root / "apps").listFiles().toList.filter(_.isDirectory).sortBy(_.getName)
      apps.foldLeft(Map("PORT" -> "8080") ++ Dotenv.load(root / ".env", log))((env, app) => env ++ Dotenv.load(app / ".env", log))
    },
  )
