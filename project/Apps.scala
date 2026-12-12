import sbt.*
import sbt.Keys.*
import org.scalajs.linker.interface.ModuleKind
import org.scalajs.sbtplugin.ScalaJSPlugin
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*
import sbtcrossproject.{CrossProject, CrossType}
import sbtcrossproject.CrossPlugin.autoImport.{JVMCrossProjectOps, JVMPlatform}
import scalajscrossproject.ScalaJSCrossPlugin.autoImport.*
import scalajscrossproject.ScalaJSCrossPlugin.autoImport.JSCrossProjectOps

/** The kinds of project an app is made of, each with what that kind always needs, so an app's
  * entry in build.sbt only adds what's particular to it. An app lives in `apps/<app>/`; its
  * projects' ids are `<app>Server`, `<app>Client` and so on, and their names come from
  * [[BuildDefaults.moduleName]].
  */
object Apps {

  /** `apps/<app>/server`: a HostedApp the host serves, with what every app's server uses:
    * platform/hosting, platform/pwa (`WebApp`) and platform/db (`context.database`, and its
    * tests' `TestDatabase`).
    */
  def server(app: String): Project =
    Project(s"${app}Server", file(s"apps/$app/server"))
      .dependsOn(LocalProject("platformHosting"), LocalProject("platformPwa"), LocalProject("platformDb") % "compile->compile;test->test", LocalProject("platformTestkit") % Test)
      .settings(libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging, Deps.zioHttpTestkit % Test))

  /** The usual app server: [[server]], with `client`'s bundle served as `/client.js` (from
    * `resources/<app>/client.js`, the `WebApp` folder named for the app) and the JVM side of
    * `shared`.
    */
  def server(app: String, client: Project, shared: CrossProject*): Project =
    shared.foldLeft(server(app))((p, s) => p.dependsOn(ClasspathDependency(LocalProject(s.jvm.id), None))).settings(serves(client -> s"$app/client.js"))

  /** `apps/<app>/client`: the app's page in the browser, an ES module served by its server, on
    * Laminar and platform/client, with the browser side of `shared`.
    */
  def client(app: String, shared: CrossProject*): Project =
    shared.foldLeft(browser(s"${app}Client", s"apps/$app/client").dependsOn(LocalProject("platformClient")))((p, s) => p.dependsOn(ClasspathDependency(LocalProject(s.js.id), None)))
      .settings(
        scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
        libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar),
      )

  /** `apps/<app>/e2e`: Playwright driving the app's real server (and its tests' helpers, such
    * as `TestDatabase`), with platform/testkit's `LocalServer` and `Chromium`. Alone:
    * `sbt <app>E2e/test`.
    */
  def e2e(app: String, server: Project): Project =
    Project(s"${app}E2e", file(s"apps/$app/e2e"))
      .dependsOn(LocalProject(server.id) % "compile->compile;test->test", LocalProject("platformTestkit") % Test)
      .settings(libraryDependencies += Deps.playwright % Test, Test / fork := true)

  /** `apps/<app>/serviceworker`: a classic script, as browsers register service workers. */
  def serviceWorker(app: String): Project =
    browser(s"${app}Serviceworker", s"apps/$app/serviceworker")
      .settings(libraryDependencies += Deps.scalajsDom)

  /** Another Scala.js entry point of an app, such as OpenSpaces' agent view. */
  def browser(id: String, dir: String): Project =
    Project(id, file(dir))
      .enablePlugins(ScalaJSPlugin)
      .settings(scalaJSUseMainModuleInitializer := true)

  /** `apps/<app>/<dir>`: code the server and the browser share. */
  def shared(app: String, dir: String = "shared"): CrossProject =
    CrossProject(s"${app}Shared", file(s"apps/$app/$dir"))(JSPlatform, JVMPlatform)
      .crossType(CrossType.Full)
      .build()
      // The cross-project plugin names it after its id; keep the folder-based name (and jar name).
      .settings(name := s"$app-shared")
      .jsSettings(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)))

  /** A server's resource generators for the bundles it serves, each at a path on its classpath:
    * `serves(feastsClient -> "feasts/client.js")`. See [[Bundle]].
    */
  def serves(bundles: (Project, String)*): Seq[Setting[?]] =
    bundles.map((client, path) => serve(client, path))

  private def serve(client: Project, path: String): Setting[?] =
    Compile / resourceGenerators += Bundle(client, path).taskValue
}

/** A Scala.js project's bundle as a resource of the server that serves it.
  *
  * Which link follows Scala.js's own `scalaJSStage`: `run` and the tests get the fast link, and
  * `release` sets `FullOptStage` for the optimized one. Both links are ordinary sbt 2 cached tasks
  * with their own output, so each reruns only when its inputs change, and nothing
  * build-generated lands in src/.
  */
object Bundle {
  def apply(project: Project, path: String): Def.Initialize[Task[Seq[File]]] = {
    val client: ProjectReference = LocalProject(project.id)
    val full   = Def.setting((client / scalaJSStage).value == FullOptStage)
    // Runs only the selected link.
    val linked = Def.taskIf { if (full.value) (client / Compile / fullLinkJS).value else (client / Compile / fastLinkJS).value }
    val dir    = Def.setting {
      if (full.value) (client / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
      else (client / Compile / fastLinkJS / scalaJSLinkerOutputDirectory).value
    }
    Def.task {
      val module = linked.value.data.publicModules.head.moduleFileName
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
}
