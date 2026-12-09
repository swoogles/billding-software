// One build for every app. Library versions live in project/Deps.scala.
// Each app's subprojects live under apps/<app>/ and their ids carry the app's name as a prefix.

import org.scalajs.linker.interface.ModuleSplitStyle

ThisBuild / scalaVersion     := Deps.scala
ThisBuild / version          := "0.1.0-SNAPSHOT"
ThisBuild / organization     := "com.billding"
ThisBuild / organizationName := "billding"
ThisBuild / testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")

Global / onChangedBuildSource := ReloadOnSourceChanges

// Production runs Java 21 (Dockerfile's base image). Releases are built on whatever JDK the machine
// has, so compile against 21's API and class format whatever runs sbt.
ThisBuild / scalacOptions ++= Seq("-release", "21")
ThisBuild / javacOptions  ++= Seq("--release", "21")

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

/** A Scala.js project's bundle as a resource of the server that serves it, at `path` in the server's
  * resource output (so `public/sw.js` is served from the classpath as `public/sw.js`).
  *
  * Which link follows Scala.js's own `scalaJSStage`: `run` and the tests get the fast link, and
  * `release` (below) sets `FullOptStage` for the optimized one. Both links are ordinary sbt 2
  * cached tasks with their own output, so each reruns only when its inputs change, and nothing
  * build-generated lands in src/.
  */
def bundle(client: Project, path: String): Def.Initialize[Task[Seq[File]]] = {
  val full   = Def.setting((client / scalaJSStage).value == FullOptStage)
  // Runs only the selected link.
  val linked = Def.taskIf { if (full.value) (client / Compile / fullLinkJS).value else (client / Compile / fastLinkJS).value }
  val dir    = Def.setting {
    if (full.value) (client / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
    else (client / Compile / fastLinkJS / scalaJSLinkerOutputDirectory).value
  }
  Def.task {
    val module = linked.value.data.publicModules.head.jsFileName
    val from   = dir.value
    val out    = (Compile / resourceManaged).value / path
    val js     = IO.read(from / module).replace(s"sourceMappingURL=$module.map", s"sourceMappingURL=${out.getName}.map")
    if (!out.exists || IO.read(out) != js) IO.write(out, js)
    val map    = from / s"$module.map"
    val mapOut = new File(out.getPath + ".map")
    if (map.exists) { IO.copyFile(map, mapOut); Seq(out, mapOut) }
    else { IO.delete(mapOut); Seq(out) }
  }
}

// zio-http 3.12.0's JS artifact reuses a local variable name in ZClient (11 "Duplicate local
// variable name" errors), which only the IR checker rejects. The OpenSpaces E2E suite runs against
// the optimized bundle to confirm it works. Re-enable once zio-http publishes a fixed build.
lazy val skipZioHttpIrCheck =
  Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false).withCheckIR(false))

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
  )

lazy val openspacesServiceworker = (project in file("apps/openspaces/serviceworker"))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    name := "openspaces-serviceworker",
    Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    libraryDependencies += Deps.scalajsDom,
  )

// OpenSpaces' server side, as a HostedApp. It runs inside the host (host/), not on its own.
lazy val openspacesServer = (project in file("apps/openspaces/server"))
  .enablePlugins(Tailwind4sPlugin)
  .dependsOn(openspacesShared.jvm, platformHosting)
  .settings(commonSettings)
  .settings(
    name := "openspaces-server",
    // public/styles.css is compiled from src/main/tailwind, with the client's classes too.
    tailwind4sScan += (openspacesClient / Compile / classDirectory).value,
    tailwind4sScan := tailwind4sScan.dependsOn(openspacesClient / Compile / compile).value,
    Compile / resourceGenerators ++= Seq(
      bundle(openspacesClient, "public/client-fastopt.js").taskValue,
      bundle(openspacesAgentview, "public/agentview.js").taskValue,
      bundle(openspacesServiceworker, "public/sw.js").taskValue,
    ),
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

lazy val distributeddiscussionClient = (project in file("apps/distributeddiscussion/client"))
  .enablePlugins(ScalaJSPlugin)
  .settings(commonSettings)
  .settings(
    name := "distributeddiscussion-client",
    Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

lazy val distributeddiscussionServiceworker = (project in file("apps/distributeddiscussion/serviceworker"))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    name := "distributeddiscussion-serviceworker",
    Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    libraryDependencies += Deps.scalajsDom,
  )

lazy val distributeddiscussionServer = (project in file("apps/distributeddiscussion/server"))
  .dependsOn(platformHosting, platformDb)
  .settings(commonSettings)
  .settings(
    name := "distributeddiscussion-server",
    Compile / resourceGenerators ++= Seq(
      bundle(distributeddiscussionClient, "distributeddiscussion/client-fastopt.js").taskValue,
      bundle(distributeddiscussionServiceworker, "distributeddiscussion/sw.js").taskValue,
    ),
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
    Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

lazy val sayingsServer = (project in file("apps/sayings/server"))
  .dependsOn(platformPwa, platformHosting, platformDb)
  .settings(commonSettings)
  .settings(
    name := "sayings-server",
    Compile / resourceGenerators ++= Seq(
      bundle(sayingsClient, "sayings/client.js").taskValue,
    ),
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
    Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

lazy val feastsServer = (project in file("apps/feasts/server"))
  .dependsOn(platformPwa, feastsShared.jvm, platformHosting, platformDb, platformClaude)
  .settings(commonSettings)
  .settings(
    name := "feasts-server",
    Compile / resourceGenerators ++= Seq(
      bundle(feastsClient, "feasts/client.js").taskValue,
    ),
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
    Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false)),
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
  )

lazy val schoolServer = (project in file("apps/school/server"))
  .dependsOn(platformPwa, schoolShared.jvm, platformHosting, platformDb, platformClaude)
  .settings(commonSettings)
  .settings(
    name := "school-server",
    Compile / resourceGenerators ++= Seq(
      bundle(schoolClient, "school/client.js").taskValue,
    ),
    libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging, Deps.zioHttpTestkit % Test),
  )

// ---------------------------------------------------------------------------------------------
// The host (host/): the one deployable, serving every app at its own subdomain
// ---------------------------------------------------------------------------------------------

import com.typesafe.sbt.packager.docker.{Cmd, DockerPermissionStrategy}

/** The commit being built, for the image tag and GIT_SHA. */
lazy val gitSha: String =
  scala.util.Try(scala.sys.process.Process("git rev-parse HEAD").!!.trim).getOrElse("dev")

lazy val host = (project in file("host"))
  .enablePlugins(JavaAppPackaging, AshScriptPlugin, DockerPlugin)
  .dependsOn(platformHosting, platformAuth, openspacesServer, familyhelloServer, distributeddiscussionServer, sayingsServer, feastsServer, schoolServer)
  .settings(commonSettings)
  .settings(
    name                := "host",
    Compile / mainClass := Some("com.billding.host.Main"),
    // The production image (`release`; deploy with tools/deploy.sh). sbt-native-packager puts the
    // dependency jars and this build's own jars in separate layers, so a deploy pushes only what
    // changed: usually a few MB of app jars.
    Docker / packageName       := "billding-software",
    Docker / version           := gitSha,
    dockerUpdateLatest         := true,
    dockerBaseImage            := "eclipse-temurin:21-jre",
    dockerExposedPorts         := Seq(8080),
    // Then each app's own jars in a layer of their own, so changing one app pushes only its layer.
    // (Third-party jars come first, then the platform and host, as the packager groups them.)
    dockerGroupLayers := {
      val apps = Seq("openspaces", "distributeddiscussion", "sayings", "feasts", "school", "familyhello")
      val byApp: PartialFunction[(xsbti.HashedVirtualFileRef, String), Int] = {
        case (_, path) if apps.exists(a => path.contains(s"/lib/com.billding.$a-")) =>
          10 + apps.indexWhere(a => path.contains(s"/lib/com.billding.$a-"))
      }
      byApp.orElse(dockerGroupLayers.value)
    },
    // Fly runs amd64 machines, whatever builds the image.
    dockerBuildOptions         ++= Seq("--platform", "linux/amd64"),
    // Root, as before: Fly's /data volume (DistributedDiscussion's audio, Sayings) is root-owned.
    dockerPermissionStrategy   := DockerPermissionStrategy.None,
    Docker / daemonUserUid     := None,
    Docker / daemonUser        := "root",
    dockerEnvVars              := Map(
      "PORT"      -> "8080",
      "JAVA_OPTS" -> "-XX:MaxRAMPercentage=60 -XX:+UseSerialGC -XX:+ExitOnOutOfMemoryError",
      "GIT_SHA"   -> gitSha,
    ),
    // DistributedDiscussion cleans up and joins recordings with ffmpeg (and ffprobe). Right after
    // FROM, so this layer is reused by every later image.
    dockerCommands := {
      val cmds = dockerCommands.value
      val from = cmds.indexWhere { case Cmd("FROM", _*) => true; case _ => false }
      val (head, tail) = cmds.splitAt(from + 1)
      head ++ Seq(Cmd("RUN", "apt-get update && apt-get install -y --no-install-recommends ffmpeg && rm -rf /var/lib/apt/lists/*")) ++ tail
    },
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
  )

// ---------------------------------------------------------------------------------------------

// The optimized bundles (Scala.js's FullOptStage) and the staged host, for production. Everything
// else (run, test) uses the fast link. Each stage's links are cached apart, so switching costs nothing.
addCommandAlias("release", "set Global / scalaJSStage := FullOptStage; host / Docker / publishLocal")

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
