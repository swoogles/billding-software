import sbt.*
import sbt.Keys.*
import org.scalajs.sbtplugin.ScalaJSPlugin
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*

/** Settings every project in the build gets, without asking for them (an AutoPlugin triggered on
  * every JVM and Scala.js project). A project's own `.settings(...)` only says what's different.
  */
object BuildDefaults extends AutoPlugin {
  override def trigger  = allRequirements
  override def requires = plugins.JvmPlugin

  override def globalSettings = Seq(
    sbt.nio.Keys.onChangedBuildSource := sbt.nio.Keys.ReloadOnSourceChanges,
  )

  override def buildSettings = Seq(
    version          := "0.1.0-SNAPSHOT",
    organization     := "com.billding",
    organizationName := "billding",
    testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework"),
    // Production runs Java 21 (HostImage's base image). Releases are built on whatever JDK the
    // machine has, so compile against 21's API and class format whatever runs sbt.
    scalacOptions ++= Seq("-release", "21"),
    javacOptions  ++= Seq("--release", "21"),
  )

  // Per project, not per build: sbt 2's %% follows the project's `platform`, so these resolve to
  // the Scala.js artifacts in a Scala.js project and the JVM ones elsewhere.
  override def projectSettings = Seq(
    name := moduleName(baseDirectory.value, (LocalRootProject / baseDirectory).value),
    // neotype-zio-json 0.7.2 (the latest) is built against zio-json 0.10, while zio-schema-json
    // needs 1.1. The codec API it uses is unchanged between them, and the test suites cover the
    // neotype JSON round trips.
    libraryDependencySchemes ++= Seq(
      "dev.zio" % "zio-json_3"      % VersionScheme.Always,
      "dev.zio" % "zio-json_sjs1_3" % VersionScheme.Always,
    ),
    libraryDependencies ++= Seq(Deps.zioTest % Test, Deps.zioTestSbt % Test, Deps.zioJson),
    // Nobody reads the Scaladoc, and packaging would otherwise build it on every release (~10 s).
    Compile / doc / sources                := Seq.empty,
    Compile / packageDoc / publishArtifact := false,
  )

  /** A project's name from where it lives, so it's never written by hand:
    * `apps/feasts/server` is `feasts-server`, `platform/auth` is `platform-auth`, and a cross
    * project's `apps/openspaces/shared/jvm` is `openspaces-shared`. The jars are named after
    * it (`com.billding.feasts-server-…jar`), which HostImage's per-app layers rely on.
    */
  def moduleName(base: File, root: File): String =
    IO.relativize(root, base) match {
      case None | Some("") => root.getName
      case Some(path) =>
        val parts = path.split('/').toList.filterNot(Set("js", "jvm"))
        parts match {
          case "apps" :: rest => rest.mkString("-")
          case all            => all.mkString("-")
        }
    }
}

/** What every Scala.js project gets on top of [[BuildDefaults]]. */
object BrowserDefaults extends AutoPlugin {
  override def trigger  = allRequirements
  override def requires = ScalaJSPlugin && BuildDefaults

  override def projectSettings = Seq(
    // Laminar and Animus inline deeply; Scala 3's default limit (32) stops some views compiling.
    scalacOptions ++= Seq("-Xmax-inlines", "150"),
    // Keep ZIO at Deps.V.zioJs (2.1.23). From 2.1.24 through 2.1.27, zio-http's browser client
    // (OpenSpaces' /ticket and admin API) gets its fiber interrupted before the request is sent
    // ("Interrupted by fibers"), so the first state sync fails and the UI stays in
    // "Reconnecting...". The OpenSpaces E2E test "user can create activity" catches it. 2.1.24's
    // stream ChannelExecutor rework is the likely cause. JVM projects use the current ZIO. Retry
    // newer versions with `sbt -DjsZio=<version>` and the E2E suite.
    // The artifact names are spelled out (zio_sjs1_3): under sbt 2, dependencyOverrides built with
    // %% don't get the platform suffix, so the pin silently matched nothing.
    dependencyOverrides ++= Seq("zio", "zio-streams", "zio-stacktracer", "zio-internal-macros", "zio-test", "zio-test-sbt")
      .map(a => "dev.zio" % s"${a}_sjs1_${scalaBinaryVersion.value}" % Deps.V.zioJs),
    // Optimized bundles ship without source maps. And zio-http 3.12.0's JS artifact reuses a local
    // variable name in ZClient (11 "Duplicate local variable name" errors), which only the IR
    // checker rejects; the OpenSpaces E2E suite runs against the bundle to confirm it works.
    // Re-enable the check once zio-http publishes a fixed build.
    Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false).withCheckIR(false)),
    // On Fly's 3 GB builder (the Dockerfile sets SCALAJS_LOW_MEMORY): optimize on one thread and
    // keep no state for a next link, so OpenSpaces' bundle fits. Locally, the faster defaults.
    Compile / fullLinkJS / scalaJSLinkerConfig ~= (config =>
      if (sys.env.contains("SCALAJS_LOW_MEMORY")) config.withParallel(false).withBatchMode(true) else config),
  )
}
