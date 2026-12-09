// One build for every app. Library versions live in project/Deps.scala.
// Each app's subprojects live under apps/<app>/ and their ids carry the app's name as a prefix.

import org.scalajs.linker.interface.ModuleSplitStyle

ThisBuild / scalaVersion     := Deps.scala
ThisBuild / version          := "0.1.0-SNAPSHOT"
ThisBuild / organization     := "com.billding"
ThisBuild / organizationName := "billding"
ThisBuild / testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")

Global / onChangedBuildSource := ReloadOnSourceChanges

// Declared per project (not at ThisBuild): %% resolves Scala.js artifacts only inside a project
// that has the Scala.js plugin enabled (sbt 2's %% follows the project's `platform`, which replaced
// sbt 1's %%%). At ThisBuild level it picked the JVM jars, which broke the shared module's JS tests.
lazy val commonSettings = Seq(
  // neotype-zio-json 0.7.2 (the latest) is built against zio-json 0.10, while zio-schema-json
  // needs 1.1. The codec API it uses is unchanged between them, and the test suites cover the
  // neotype JSON round trips.
  libraryDependencySchemes ++= Seq(
    "dev.zio" % "zio-json_3"      % VersionScheme.Always,
    "dev.zio" % "zio-json_sjs1_3" % VersionScheme.Always,
  ),
  libraryDependencies ++= Seq(Deps.zioTest % Test, Deps.zioTestSbt % Test, Deps.zioJson),
  // Nobody reads the Scaladoc, and `stage` would otherwise build it on every deploy (~10 s).
  Compile / doc / sources                := Seq.empty,
  Compile / packageDoc / publishArtifact := false,
)

// Scala.js only: keep ZIO at Deps.V.zioJs (2.1.23). From 2.1.24 through 2.1.27, zio-http's browser
// client (used for /ticket and the admin API) gets its fiber interrupted before the request is
// sent ("Interrupted by fibers"), so the first state sync fails and the UI stays in
// "Reconnecting...". The OpenSpaces E2E test "user can create activity" catches it. 2.1.24's stream
// ChannelExecutor rework is the likely cause. JVM projects use the current ZIO. Retry newer
// versions with `sbt -DjsZio=<version>` and the E2E suite.
// The artifact names are spelled out (zio_sjs1_3): under sbt 2, dependencyOverrides built with %%
// don't get the platform suffix, so the pin silently matched nothing and ZIO 2.1.27 came back.
// `show openspacesClient/Compile/dependencyClasspath | grep zio_sjs1` should list 2.1.23.
lazy val jsZioPin = dependencyOverrides ++= Seq("zio", "zio-streams", "zio-stacktracer", "zio-internal-macros", "zio-test", "zio-test-sbt")
  .map(a => "dev.zio" % s"${a}_sjs1_${scalaBinaryVersion.value}" % Deps.V.zioJs)

// Where an app's JS bundles go: its server serves them from its resources. Scala.js's artifactPath
// is a VirtualFileRef under sbt 2.
def publicJs(name: String) = Def.setting {
  fileConverter.value.toVirtualFile((baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "public" / name).toPath)
}

// zio-http 3.12.0's JS artifact reuses a local variable name in ZClient (11 "Duplicate local
// variable name" errors), which only the IR checker rejects. The OpenSpaces E2E suite runs against
// the optimized bundle to confirm it works. Re-enable once zio-http publishes a fixed build.
lazy val skipZioHttpIrCheck =
  Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false).withCheckIR(false))

// ---------------------------------------------------------------------------------------------
// Platform: code every app shares (platform/)
// ---------------------------------------------------------------------------------------------

// The HostedApp contract and the host that serves every app by subdomain.
lazy val platformHosting = (project in file("platform/hosting"))
  .settings(commonSettings)
  .settings(
    name := "platform-hosting",
    libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging),
  )

// The shared Postgres database: a connection pool and per-app schema migrations.
lazy val platformDb = (project in file("platform/db"))
  .settings(commonSettings)
  .settings(
    name := "platform-db",
    libraryDependencies ++= Seq(Deps.zio, Deps.postgres, Deps.hikari, Deps.flyway, Deps.flywayPostgres),
  )

// Claude for any app: the official SDK, configured from ANTHROPIC_API_KEY, with logging.
lazy val platformClaude = (project in file("platform/claude"))
  .settings(commonSettings)
  .settings(
    name := "platform-claude",
    libraryDependencies ++= Seq(Deps.zio, Deps.anthropic),
  )

// Installable apps: each app's manifest, offline service worker and icons, from a few facts.
lazy val platformPwa = (project in file("platform/pwa"))
  .settings(commonSettings)
  .settings(
    name := "platform-pwa",
    libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp),
  )

// The browser half every app's client shares: service worker registration, the All apps link.
lazy val platformClient = (project in file("platform/client"))
  .enablePlugins(ScalaJSPlugin)
  .settings(commonSettings)
  .settings(
    name := "platform-client",
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

// Central sign-in: the auth server (auth.<domain>), grants, and the gate for members-only apps.
lazy val platformAuth = (project in file("platform/auth"))
  .dependsOn(platformHosting, platformDb, platformPwa)
  .settings(commonSettings)
  .settings(
    name := "platform-auth",
    libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.angusMail, Deps.zioHttpTestkit % Test),
  )

// ---------------------------------------------------------------------------------------------
// OpenSpaces (apps/openspaces)
// ---------------------------------------------------------------------------------------------

lazy val openspacesShared =
  crossProject(JSPlatform, JVMPlatform).in(file("apps/openspaces/shared_code"))
    .settings(commonSettings)
    .settings(
      name := "openspaces-shared",
      libraryDependencies ++= Seq(
        Deps.zioHttp,
        Deps.zioSchema,
        Deps.zioSchemaJson,
        Deps.zioSchemaDerivation,
        Deps.neotype,
        Deps.neotypeZioJson,
        Deps.neotypeZioSchema,
      ),
    )
    .jsSettings(
      jsZioPin,
      scalaJSLinkerConfig ~= {
        _.withModuleKind(ModuleKind.ESModule)
          .withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List("livechart")))
      },
    )

lazy val openspacesClient = (project in file("apps/openspaces/client"))
  .enablePlugins(ScalaJSPlugin, Tailwind4sPlugin)
  .dependsOn(openspacesShared.js)
  .settings(commonSettings)
  .settings(
    // tw"…" here is checked against the server's theme; the CSS is in the server's stylesheet.
    tailwind4sSource := (LocalRootProject / baseDirectory).value / "apps" / "openspaces" / "server" / "src" / "main" / "tailwind",
    tailwind4sCompile / skip := true,
    jsZioPin,
    skipZioHttpIrCheck,
    name := "openspaces-client",
    Compile / fastOptJS / artifactPath := publicJs("client-fastopt.js").value,
    Compile / fullOptJS / artifactPath := publicJs("client-fastopt.js").value,
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= {
      _.withModuleKind(ModuleKind.ESModule)
        .withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List("livechart")))
    },
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.animus, Deps.laminar, Deps.laminextWs),
  )

// The schedule as an MCP Apps view: a small entry point that renders the web app's own
// components (it depends on the client for them) from state fetched through the MCP host.
// A classic script, not an ES module, so a sandboxed view can load it without CORS.
lazy val openspacesAgentview = (project in file("apps/openspaces/agentview"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(openspacesClient)
  .settings(commonSettings)
  .settings(
    jsZioPin,
    skipZioHttpIrCheck,
    name := "openspaces-agentview",
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.NoModule)),
    Compile / fastOptJS / artifactPath := publicJs("agentview.js").value,
    Compile / fullOptJS / artifactPath := publicJs("agentview.js").value,
  )

lazy val openspacesServiceworker = (project in file("apps/openspaces/serviceworker"))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    name := "openspaces-serviceworker",
    Compile / fastOptJS / artifactPath := publicJs("sw.js").value,
    Compile / fullOptJS / artifactPath := publicJs("sw.js").value,
    Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    libraryDependencies += Deps.scalajsDom,
  )

// OpenSpaces' server side, as a HostedApp. It runs inside the host (host/), not on its own.
/** Set in the Docker build: use OpenSpaces' committed stylesheet instead of running Tailwind. */
lazy val tailwindPrebuilt = sys.env.get("TAILWIND_PREBUILT").contains("true")

lazy val openspacesServer = (project in file("apps/openspaces/server"))
  .enablePlugins(Tailwind4sPlugin)
  .dependsOn(openspacesShared.jvm, platformHosting)
  .settings(commonSettings)
  .settings(
    // public/styles.css is compiled from src/main/tailwind, with the client's classes too.
    tailwind4sScan += (openspacesClient / Compile / classDirectory).value,
    tailwind4sScan := tailwind4sScan.dependsOn(openspacesClient / Compile / compile).value,
    // Fly's builders hang running Tailwind's compiler, so the Docker build (TAILWIND_PREBUILT=true)
    // uses the stylesheet the last local build wrote to src/main/prebuilt instead. Every local
    // build refreshes that copy: commit it with the change that altered it.
    tailwind4sCompile / skip := tailwindPrebuilt,
    Compile / unmanagedResourceDirectories ++=
      (if (tailwindPrebuilt) Seq(baseDirectory.value / "src" / "main" / "prebuilt") else Nil),
    Compile / resources := {
      val all = (Compile / resources).value
      val managed = (Compile / resourceManaged).value
      if (tailwindPrebuilt)
        // A copy compiled by an earlier, non-prebuilt build in the same target/ would clash.
        all.filterNot(f => f.getPath.startsWith(managed.getPath) && f.getName == "styles.css")
      else {
        all.find(f => f.getPath.replace('\\', '/').endsWith("public/styles.css")).foreach { compiled =>
          val kept = baseDirectory.value / "src" / "main" / "prebuilt" / "public" / "styles.css"
          if (!kept.exists || IO.read(kept) != IO.read(compiled)) IO.copyFile(compiled, kept)
        }
        all
      }
    },
    name := "openspaces-server",
    // The E2E and WebSocket suites load the JS bundles from the server's resources, which git
    // doesn't track, so every test run (test, testOnly, testQuick) builds them first.
    Test / compile := ((Test / compile)
      .dependsOn(openspacesClient / Compile / fastOptJS)
      .dependsOn(openspacesServiceworker / Compile / fastOptJS)
      .dependsOn(openspacesAgentview / Compile / fastOptJS)).value,

    libraryDependencies ++= Seq(
      Deps.zio,
      Deps.zioDirect,
      Deps.zioHttpTestkit,
      Deps.zioLogging,
      Deps.zioHttpMcp,
      Deps.magnum,
      Deps.postgres,
      Deps.hikari,
      Deps.flyway,
      Deps.flywayPostgres,
      // E2E testing with Playwright
      Deps.playwright % Test,
    ),
  )

// ---------------------------------------------------------------------------------------------
// Family hello (apps/familyhello): a placeholder, and the smallest example of a new app
// ---------------------------------------------------------------------------------------------

lazy val familyhelloServer = (project in file("apps/familyhello/server"))
  .dependsOn(platformHosting)
  .settings(commonSettings)
  .settings(
    name := "familyhello-server",
    libraryDependencies += Deps.zioHttpMcp,
  )

// ---------------------------------------------------------------------------------------------
// DistributedDiscussion (apps/distributeddiscussion): asynchronous podcasting
// ---------------------------------------------------------------------------------------------

// Its server serves the bundles from resources/distributeddiscussion/, not public/: every app's
// resources share one classpath in the host, and OpenSpaces already has public/index.html.
def ddJs(name: String) = Def.setting {
  fileConverter.value.toVirtualFile(
    (baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "distributeddiscussion" / name).toPath
  )
}

lazy val distributeddiscussionClient = (project in file("apps/distributeddiscussion/client"))
  .enablePlugins(ScalaJSPlugin)
  .settings(commonSettings)
  .settings(
    name := "distributeddiscussion-client",
    Compile / fastOptJS / artifactPath := ddJs("client-fastopt.js").value,
    Compile / fullOptJS / artifactPath := ddJs("client-fastopt.js").value,
    Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

lazy val distributeddiscussionServiceworker = (project in file("apps/distributeddiscussion/serviceworker"))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    name := "distributeddiscussion-serviceworker",
    Compile / fastOptJS / artifactPath := ddJs("sw.js").value,
    Compile / fullOptJS / artifactPath := ddJs("sw.js").value,
    Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    libraryDependencies += Deps.scalajsDom,
  )

lazy val distributeddiscussionServer = (project in file("apps/distributeddiscussion/server"))
  .dependsOn(platformHosting, platformDb)
  .settings(commonSettings)
  .settings(
    name := "distributeddiscussion-server",
    libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging, Deps.magnum, Deps.zioHttpTestkit % Test),
  )

// ---------------------------------------------------------------------------------------------
// Sayings (apps/sayings): the family's notebook of things our daughter says
// ---------------------------------------------------------------------------------------------

lazy val sayingsClient = (project in file("apps/sayings/client"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(platformClient)
  .settings(commonSettings)
  .settings(
    name := "sayings-client",
    Compile / fastOptJS / artifactPath := Def.setting {
      fileConverter.value.toVirtualFile((baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "sayings" / "client.js").toPath)
    }.value,
    Compile / fullOptJS / artifactPath := (Compile / fastOptJS / artifactPath).value,
    Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

lazy val sayingsServer = (project in file("apps/sayings/server"))
  .dependsOn(platformPwa, platformHosting, platformDb)
  .settings(commonSettings)
  .settings(
    name := "sayings-server",
    libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging, Deps.zioHttpTestkit % Test),
  )

// ---------------------------------------------------------------------------------------------
// Family Feasts (apps/feasts): the family's recipes and grocery list
// ---------------------------------------------------------------------------------------------

// The recipe model and cookbook logic (amounts, units, ingredient lines, search), shared by the
// server and the browser.
lazy val feastsShared =
  crossProject(JSPlatform, JVMPlatform).in(file("apps/feasts/shared"))
    .settings(commonSettings)
    .settings(name := "feasts-shared")
    .jsSettings(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)))

lazy val feastsClient = (project in file("apps/feasts/client"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(feastsShared.js, platformClient)
  .settings(commonSettings)
  .settings(
    name := "feasts-client",
    Compile / fastOptJS / artifactPath := Def.setting {
      fileConverter.value.toVirtualFile((baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "feasts" / "client.js").toPath)
    }.value,
    Compile / fullOptJS / artifactPath := (Compile / fastOptJS / artifactPath).value,
    Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

lazy val feastsServer = (project in file("apps/feasts/server"))
  .dependsOn(platformPwa, feastsShared.jvm, platformHosting, platformDb, platformClaude)
  .settings(commonSettings)
  .settings(
    name := "feasts-server",
    libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging, Deps.jsoup, Deps.zioHttpTestkit % Test),
  )

// ---------------------------------------------------------------------------------------------
// School (apps/school): what's for lunch, read from the district's monthly menu PDF
// ---------------------------------------------------------------------------------------------

lazy val schoolShared =
  crossProject(JSPlatform, JVMPlatform).in(file("apps/school/shared"))
    .settings(commonSettings)
    .settings(name := "school-shared")
    .jsSettings(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)))

lazy val schoolClient = (project in file("apps/school/client"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(schoolShared.js, platformClient)
  .settings(commonSettings)
  .settings(
    name := "school-client",
    Compile / fastOptJS / artifactPath := Def.setting {
      fileConverter.value.toVirtualFile((baseDirectory.value.getParentFile / "server" / "src" / "main" / "resources" / "school" / "client.js").toPath)
    }.value,
    Compile / fullOptJS / artifactPath := (Compile / fastOptJS / artifactPath).value,
    Compile / fullOptJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

lazy val schoolServer = (project in file("apps/school/server"))
  .dependsOn(platformPwa, schoolShared.jvm, platformHosting, platformDb, platformClaude)
  .settings(commonSettings)
  .settings(
    name := "school-server",
    libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging, Deps.zioHttpTestkit % Test),
  )

// ---------------------------------------------------------------------------------------------
// The host (host/): the one deployable, serving every app at its own subdomain
// ---------------------------------------------------------------------------------------------

lazy val host = (project in file("host"))
  .enablePlugins(JavaAppPackaging, AshScriptPlugin)
  .dependsOn(platformHosting, platformAuth, openspacesServer, familyhelloServer, distributeddiscussionServer, sayingsServer, feastsServer, schoolServer)
  .settings(commonSettings)
  .settings(
    name                := "host",
    Compile / mainClass := Some("com.billding.host.Main"),
    // Forked, so `run / envVars` below applies to `sbt host/run` too, not only to runReload.
    run / fork          := true,
    // The repo's own .env (host and auth settings), then every app's apps/<app>/.env, merged.
    // Locally the apps are at http://<subdomain>.localhost:8080.
    run / envVars := {
      val log  = streams.value.log
      val root = baseDirectory.value.getParentFile
      val apps = (root / "apps").listFiles().toList.filter(_.isDirectory).sortBy(_.getName)
      apps.foldLeft(Map("PORT" -> "8080") ++ Dotenv.load(root / ".env", log))((env, app) => env ++ Dotenv.load(app / ".env", log))
    },
    // Production packaging uses full optimized frontend artifacts
    stage := (stage
      .dependsOn(schoolClient / Compile / fullOptJS)
      .dependsOn(feastsClient / Compile / fullOptJS)
      .dependsOn(sayingsClient / Compile / fullOptJS)
      .dependsOn(distributeddiscussionClient / Compile / fullOptJS)
      .dependsOn(distributeddiscussionServiceworker / Compile / fullOptJS)
      .dependsOn(openspacesClient / Compile / fullOptJS)
      .dependsOn(openspacesServiceworker / Compile / fullOptJS)
      .dependsOn(openspacesAgentview / Compile / fullOptJS)).value,
    // Development run keeps fast frontend artifacts up to date
    Compile / runReload := ((Compile / runReload)
      .dependsOn(schoolClient / Compile / fastOptJS)
      .dependsOn(feastsClient / Compile / fastOptJS)
      .dependsOn(sayingsClient / Compile / fastOptJS)
      .dependsOn(distributeddiscussionClient / Compile / fastOptJS)
      .dependsOn(distributeddiscussionServiceworker / Compile / fastOptJS)
      .dependsOn(openspacesClient / Compile / fastOptJS)
      .dependsOn(openspacesServiceworker / Compile / fastOptJS)
      .dependsOn(openspacesAgentview / Compile / fastOptJS)).value,
  )

// ---------------------------------------------------------------------------------------------

lazy val root = (project in file("."))
  .aggregate(
    platformHosting,
    platformDb,
    platformClaude,
    platformAuth,
    platformPwa,
    platformClient,
    openspacesShared.js,
    openspacesShared.jvm,
    openspacesClient,
    openspacesAgentview,
    openspacesServiceworker,
    openspacesServer,
    familyhelloServer,
    distributeddiscussionClient,
    distributeddiscussionServiceworker,
    distributeddiscussionServer,
    sayingsClient,
    sayingsServer,
    feastsShared.js,
    feastsShared.jvm,
    feastsClient,
    feastsServer,
    schoolShared.js,
    schoolShared.jvm,
    schoolClient,
    schoolServer,
    host,
  )
  .settings(
    name  := "billding-software",
    stage := (host / stage).value,
  )
