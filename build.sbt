// One build for every app. What every project gets is in project/BuildDefaults.scala (applied
// automatically); the kinds of project an app is made of are in project/Apps.scala; library
// versions are in project/Deps.scala; the production image is project/HostImage.scala.
// Each app lives in apps/<app>/, and its projects' names come from their folders.

// Here rather than in BuildDefaults: sbt 2 warns about every project unless build.sbt sets it.
ThisBuild / scalaVersion := Deps.scala

// ---------------------------------------------------------------------------------------------
// Platform: code every app shares (platform/)
// ---------------------------------------------------------------------------------------------

// The HostedApp contract and the host that serves every app by subdomain.
lazy val platformHosting = (project in file("platform/hosting"))
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging))

// The shared Postgres database: a connection pool and per-app schema migrations.
lazy val platformDb = (project in file("platform/db"))
  .dependsOn(platformHosting)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.postgres, Deps.hikari, Deps.flyway, Deps.flywayPostgres))

// Claude for any app: the official SDK, configured from ANTHROPIC_API_KEY, with logging.
lazy val platformClaude = (project in file("platform/claude"))
  .dependsOn(platformHosting)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.anthropic))

// Installable apps: each app's manifest, offline service worker and icons, from a few facts.
lazy val platformPwa = (project in file("platform/pwa"))
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp))

// The browser half every app's client shares: service worker registration, the All apps link.
lazy val platformClient = (project in file("platform/client"))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

// Email for any app (one SMTP account, AUTH_SMTP_*): sign-in links, Secret Santa's letters.
lazy val platformMail = (project in file("platform/mail"))
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.angusMail))

// Central sign-in: the auth server (auth.<domain>), grants, and the gate for members-only apps.
lazy val platformAuth = (project in file("platform/auth"))
  .dependsOn(platformHosting, platformDb, platformPwa, platformMail)
  .settings(libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioHttpTestkit % Test))

// ---------------------------------------------------------------------------------------------
// OpenSpaces (apps/openspaces): unconference topics, votes and the schedule
// ---------------------------------------------------------------------------------------------

lazy val openspacesShared = Apps.shared("openspaces", "shared_code")
  .settings(libraryDependencies ++= Seq(
    Deps.zioHttp, Deps.zioSchema, Deps.zioSchemaJson, Deps.zioSchemaDerivation,
    Deps.neotype, Deps.neotypeZioJson, Deps.neotypeZioSchema,
  ))

lazy val openspacesClient = Apps.client("openspaces")
  .enablePlugins(Tailwind4sPlugin)
  .dependsOn(openspacesShared.js, platformClient)
  .settings(
    // tw"…" here is checked against the server's theme; the CSS is in the server's stylesheet.
    tailwind4sSource := (LocalRootProject / baseDirectory).value / "apps" / "openspaces" / "server" / "src" / "main" / "tailwind",
    tailwind4sCompile / skip := true,
    libraryDependencies ++= Seq(Deps.animus, Deps.laminextWs),
  )

// The schedule as an MCP Apps view: a small entry point that renders the web app's own
// components (it depends on the client for them) from state fetched through the MCP host.
// A classic script, not an ES module, so a sandboxed view can load it without CORS.
lazy val openspacesAgentview = Apps.browser("openspacesAgentview", "apps/openspaces/agentview")
  .dependsOn(openspacesClient)
  .settings(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.NoModule)))

lazy val openspacesServiceworker = Apps.serviceWorker("openspaces")

lazy val openspacesServer = Apps.server("openspaces")
  .enablePlugins(Tailwind4sPlugin)
  .dependsOn(openspacesShared.jvm, platformPwa)
  .settings(
    // public/styles.css is compiled from src/main/tailwind, with the client's classes too.
    tailwind4sScan += (openspacesClient / Compile / classDirectory).value,
    tailwind4sScan := tailwind4sScan.dependsOn(openspacesClient / Compile / compile).value,
    Apps.serves(
      openspacesClient        -> "public/client-fastopt.js",
      openspacesAgentview     -> "public/agentview.js",
      openspacesServiceworker -> "public/sw.js",
    ),
    libraryDependencies ++= Seq(
      Deps.zioDirect, Deps.zioHttpTestkit, Deps.zioHttpMcp,
      Deps.magnum, Deps.postgres, Deps.hikari, Deps.flyway, Deps.flywayPostgres,
      Deps.playwright % Test, // E2E tests
    ),
  )


// ---------------------------------------------------------------------------------------------
// DistributedDiscussion (apps/distributeddiscussion): asynchronous podcasting
// ---------------------------------------------------------------------------------------------

lazy val distributeddiscussionClient        = Apps.client("distributeddiscussion").dependsOn(platformClient)

lazy val distributeddiscussionServer = Apps.server("distributeddiscussion")
  .dependsOn(platformDb, platformPwa)
  .settings(
    // Under resources/distributeddiscussion/, not public/: every app's resources share one
    // classpath in the host, and OpenSpaces already has public/index.html.
    Apps.serves(distributeddiscussionClient -> "distributeddiscussion/client.js"),
    libraryDependencies += Deps.magnum,
  )

// ---------------------------------------------------------------------------------------------
// Sayings (apps/sayings): the family's notebook of things our daughter says
// ---------------------------------------------------------------------------------------------

lazy val sayingsClient = Apps.client("sayings").dependsOn(platformClient)

lazy val sayingsServer = Apps.server("sayings")
  .dependsOn(platformPwa, platformDb)
  .settings(Apps.serves(sayingsClient -> "sayings/client.js"))

// ---------------------------------------------------------------------------------------------
// Family Feasts (apps/feasts): the family's recipes and grocery list
// ---------------------------------------------------------------------------------------------

// The recipe model and cookbook logic (amounts, units, ingredient lines, search).
lazy val feastsShared = Apps.shared("feasts")

lazy val feastsClient = Apps.client("feasts").dependsOn(feastsShared.js, platformClient)

lazy val feastsServer = Apps.server("feasts")
  .dependsOn(feastsShared.jvm, platformPwa, platformDb, platformClaude)
  .settings(
    Apps.serves(feastsClient -> "feasts/client.js"),
    libraryDependencies += Deps.jsoup,
  )

// ---------------------------------------------------------------------------------------------
// School (apps/school): what's for lunch, read from the district's monthly menu PDF
// ---------------------------------------------------------------------------------------------

lazy val schoolShared = Apps.shared("school")

lazy val schoolClient = Apps.client("school").dependsOn(schoolShared.js, platformClient)

lazy val schoolServer = Apps.server("school")
  .dependsOn(schoolShared.jvm, platformPwa, platformDb, platformClaude)
  .settings(Apps.serves(schoolClient -> "school/client.js"))

// ---------------------------------------------------------------------------------------------
// cb-bus (apps/cbbus): the unofficial Crested Butte RTA bus schedule and trip planner. All in the
// browser, from a bundled timetable, and usable offline; the server only serves its files.
// ---------------------------------------------------------------------------------------------

// The timetable, stops and plans, shared by the page and its service worker.
lazy val cbbusCommon = (project in file("apps/cbbus/common"))
  .enablePlugins(ScalaJSPlugin)
  .settings(libraryDependencies ++= Seq(Deps.javaTimeJs, Deps.javaTimeJsTzdb))

lazy val cbbusClient = Apps.client("cbbus")
  .dependsOn(cbbusCommon, platformClient)
  .settings(
    scalacOptions ++= Seq("-Xmax-inlines", "150"),
    libraryDependencies ++= Seq(Deps.waypoint, Deps.animus),
  )

// platform/pwa's worker, with each release kept whole and offered as "Update app" (WhenAsked).
lazy val cbbusServer = Apps.server("cbbus")
  .dependsOn(platformPwa)
  .settings(
    Apps.serves(cbbusClient -> s"cbbus/${CbBus.BundlePath}"),
    Compile / sourceGenerators += CbBus.offlineFiles.taskValue,
  )

// End-to-end tests: Playwright drives the app through its real server. Alone:
// `sbt cbbusE2e/test`.
lazy val cbbusE2e = (project in file("apps/cbbus/e2e"))
  .dependsOn(cbbusServer)
  .settings(
    libraryDependencies += Deps.playwright % Test,
    Test / fork := true,
  )

// ---------------------------------------------------------------------------------------------
// Embouteillage (apps/traffic): a traffic simulator, all in the browser; the server only serves
// its files. Moved in from swoogles/TrafficSimulation.
// ---------------------------------------------------------------------------------------------

lazy val trafficClient = Apps.client("traffic")
  .dependsOn(platformClient)
  .settings(libraryDependencies ++= Seq(Deps.squants, Deps.scalatest % Test))

// platform/pwa's worker, with each release kept whole and offered as "Update app" (WhenAsked).
lazy val trafficServer = Apps.server("traffic")
  .dependsOn(platformPwa)
  .settings(Apps.serves(trafficClient -> "traffic/main.js"))

// End-to-end tests: Playwright drives the app through its real server. Alone:
// `sbt trafficE2e/test`.
lazy val trafficE2e = (project in file("apps/traffic/e2e"))
  .dependsOn(trafficServer)
  .settings(
    libraryDependencies += Deps.playwright % Test,
    Test / fork := true,
  )

// ---------------------------------------------------------------------------------------------
// Secret Santa (apps/santa): gift exchanges that draw names, email each giver their person, and
// keep the year's draw for wish lists and gift tracking. Moved in from swoogles/SecretSanta.
// ---------------------------------------------------------------------------------------------

lazy val santaShared = Apps.shared("santa")

lazy val santaClient = Apps.client("santa").dependsOn(santaShared.js, platformClient)

lazy val santaServer = Apps.server("santa")
  .dependsOn(santaShared.jvm, platformPwa, platformDb % "compile->compile;test->test", platformMail)
  .settings(Apps.serves(santaClient -> "santa/client.js"))

// End-to-end tests: Playwright through the real routes and a throwaway database in the local
// Postgres. Alone: `sbt santaE2e/test`.
lazy val santaE2e = (project in file("apps/santa/e2e"))
  .dependsOn(santaServer % "compile->compile;test->test")
  .settings(
    libraryDependencies += Deps.playwright % Test,
    Test / fork := true,
  )

// ---------------------------------------------------------------------------------------------
// Learn your lines (apps/lines): memorizing a part, the revival of memorizemylines.com. Public
// plays for anyone; your own scripts behind sign-in. From swoogles/PublicDomainScripts.
// ---------------------------------------------------------------------------------------------

// The script format, its parser and the practice views, shared by the page and the server.
lazy val linesShared = Apps.shared("lines")

lazy val linesClient = Apps.client("lines").dependsOn(linesShared.js, platformClient)

lazy val linesServer = Apps.server("lines")
  .dependsOn(linesShared.jvm, platformPwa, platformDb % "compile->compile;test->test")
  .settings(Apps.serves(linesClient -> "lines/client.js"))

// End-to-end tests: Playwright through the real routes. Alone: `sbt linesE2e/test`.
lazy val linesE2e = (project in file("apps/lines/e2e"))
  .dependsOn(linesServer % "compile->compile;test->test")
  .settings(
    libraryDependencies += Deps.playwright % Test,
    Test / fork := true,
  )

// ---------------------------------------------------------------------------------------------
// Move the Butte (apps/dance): the show's countdown, schedule, videos and to-dos
// ---------------------------------------------------------------------------------------------

// The schedule, pieces and each person's picks.
lazy val danceShared = Apps.shared("dance")

lazy val danceClient = Apps.client("dance").dependsOn(danceShared.js, platformClient)

lazy val danceServer = Apps.server("dance")
  .dependsOn(danceShared.jvm, platformPwa, platformDb % "compile->compile;test->test")
  .settings(Apps.serves(danceClient -> "dance/client.js"))

// ---------------------------------------------------------------------------------------------
// The host (host/): the one deployable, serving every app at its own subdomain
// ---------------------------------------------------------------------------------------------

lazy val host = (project in file("host"))
  .enablePlugins(HostImage)
  .dependsOn(platformAuth, openspacesServer, distributeddiscussionServer, sayingsServer, feastsServer, schoolServer, cbbusServer, trafficServer, santaServer, linesServer, danceServer)
  .settings(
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
