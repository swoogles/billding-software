import sbt.*
import sbt.Keys.*
import org.scalajs.linker.interface.ModuleKind
import org.scalajs.sbtplugin.ScalaJSPlugin
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*
import sbtcrossproject.{CrossProject, CrossType}
import sbtcrossproject.CrossPlugin.autoImport.{JVMCrossProjectOps, JVMPlatform, toCrossClasspathDependency}
import scalajscrossproject.ScalaJSCrossPlugin.autoImport.*
import scalajscrossproject.ScalaJSCrossPlugin.autoImport.JSCrossProjectOps
import com.jamesward.tailwind4s.sbt.Tailwind4sPlugin
import com.jamesward.tailwind4s.sbt.Tailwind4sPlugin.autoImport.*

/** An app: its projects, from one line of build.sbt (`Apps.fullStack("feasts")`). sbt finds every
  * project in it, as it does a cross project's; their ids are the usual `feastsServer`,
  * `feastsClient`, `feastsSharedJVM`, … so `sbt feastsServer/test` works as before.
  */
final class FullStack(
    val shared: Option[CrossProject],
    val client: Project,
    val agentview: Option[Project],
    val server: Project,
    val e2e: Option[Project],
) extends CompositeProject {
  def componentProjects: Seq[Project] =
    shared.toSeq.flatMap(_.componentProjects) ++ Seq(client) ++ agentview ++ Seq(server) ++ e2e
}

/** The kinds of project an app is made of, each with what that kind always needs, so an app's
  * entry in build.sbt only adds what's particular to it. An app lives in `apps/<app>/`; its
  * projects' ids are `<app>Server`, `<app>Client` and so on, and their names come from
  * [[BuildDefaults.moduleName]].
  */
object Apps {

  /** Every project of `apps/<app>/`, from what's in its folder:
    *
    *   - `shared/` (if there is one): code the server and the browser share, a cross project;
    *   - `client/`: the page, served as `/client.js`;
    *   - `agentview/` (if there is one): an MCP Apps view, served as `/agentview.js`;
    *   - `server/`: the HostedApp;
    *   - `e2e/` (if there is one): Playwright through the real server.
    *
    * With `server/src/main/tailwind/`, its stylesheets are compiled by tailwind4s into
    * `resources/<app>/` (`app.css`), with the classes the client's `tw"…"` uses, checked against
    * that theme when the client compiles.
    *
    * `serverDependsOn` names the platform pieces beyond the standard ones (platformLlm,
    * platformMail), so which apps use them stays visible in build.sbt; `sharedDependsOn` does the
    * same for `shared/` (platformCookbook). `serverDependsOnApps` names other apps whose servers
    * this one calls in-process (Feasts calls List's Groceries). They're lazy vals, so their order in
    * build.sbt doesn't matter, but two apps can't name each other: that's a cycle sbt can't load.
    */
  def fullStack(
      app: String,
      serverDependsOn: Seq[Project] = Nil,
      sharedDependsOn: Seq[CrossProject] = Nil,
      serverDependsOnApps: Seq[FullStack] = Nil,
      serverSettings: Seq[Setting[?]] = Nil,
      clientSettings: Seq[Setting[?]] = Nil,
      sharedSettings: Seq[Setting[?]] = Nil,
      sharedJsSettings: Seq[Setting[?]] = Nil,
  ): FullStack = {
    def has(dir: String) = file(s"apps/$app/$dir").isDirectory
    val sharedProject = Option.when(has("shared"))(
      sharedDependsOn.foldLeft(shared(app))((p, lib) => p.dependsOn(lib)).settings(sharedSettings*).jsSettings(sharedJsSettings*)
    )
    val clientProject = client(app, sharedProject.toSeq*).settings(clientSettings*)
    val view = Option.when(has("agentview"))(
      browser(s"${app}Agentview", s"apps/$app/agentview")
        .dependsOn(ClasspathDependency(LocalProject(clientProject.id), None))
        // A classic script, not an ES module, so a sandboxed view can load it without CORS.
        .settings(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.NoModule)))
    )
    val serverProject = (serverDependsOn ++ serverDependsOnApps.map(_.server)).map(_.id)
      .foldLeft(server(app, clientProject, sharedProject.toSeq*))((p, dep) => p.dependsOn(ClasspathDependency(LocalProject(dep), None)))
      .settings(view.toSeq.map(v => serve(v, s"$app/agentview.js"))*)
      .settings(serverSettings*)
    val e2eProject = Option.when(has("e2e"))(e2e(app, serverProject))
    if (has("server/src/main/tailwind")) {
      val (c, s) = tailwind(app, clientProject, serverProject)
      new FullStack(sharedProject, c, view, s, e2eProject)
    } else new FullStack(sharedProject, clientProject, view, serverProject, e2eProject)
  }

  /** tailwind4s across an app's client and server: the stylesheets are the server's
    * (`src/main/tailwind/`), compiled into its `resources/<app>/` with the classes the client's
    * compiled code mentions; the client only checks its `tw"…"` against the same theme.
    */
  private def tailwind(app: String, client: Project, server: Project): (Project, Project) = {
    val sheets = file(s"apps/$app/server/src/main/tailwind").getAbsoluteFile
    val clientRef = LocalProject(client.id)
    (
      client.enablePlugins(Tailwind4sPlugin).settings(
        tailwind4sSource := sheets,
        tailwind4sCompile / skip := true,
      ),
      server.enablePlugins(Tailwind4sPlugin).settings(
        tailwind4sTarget := (Compile / resourceManaged).value / app,
        tailwind4sScan += (clientRef / Compile / classDirectory).value,
        tailwind4sScan := tailwind4sScan.dependsOn(clientRef / Compile / compile).value,
      ),
    )
  }

  /** `apps/<app>/server`: a HostedApp the host serves, with what every app's server uses:
    * platform/hosting, platform/pwa (`WebApp`), platform/db (`context.database`), platform/testkit
    * for its tests (`TestDatabase`) and an MCP server (zio-http-mcp).
    */
  def server(app: String): Project =
    Project(s"${app}Server", file(s"apps/$app/server"))
      .dependsOn(LocalProject("platformHosting"), LocalProject("platformPwa"), LocalProject("platformDb"), LocalProject("platformTestkit") % Test)
      .settings(
        libraryDependencies ++= Seq(Deps.zio, Deps.zioHttp, Deps.zioLogging, Deps.zioHttpMcp, Deps.zioHttpTestkit % Test),
        retestsWhenServedFilesChange(LocalProject(s"${app}Server")),
      )

  /** sbt's `test` skips a test that passed until something it uses changes, but misses changes to
    * generated resources: a new client bundle or stylesheet would leave a browser test "passed"
    * without running. This counts what `server` serves. Uncached, or sbt would key this very
    * setting by the files' names and never read them again.
    */
  private def retestsWhenServedFilesChange(server: ProjectReference): Setting[?] =
    Test / extraTestDigests := Def.uncached {
      (Test / extraTestDigests).value ++ (server / Compile / resources).value
        .filter(f => f.isFile && !f.getName.endsWith(".map"))
        .sortBy(_.getPath)
        .map(f => sbt.util.Digest.sha256Hash(f.toPath))
    }

  /** The usual app server: [[server]], with `client`'s bundle served as `/client.js` (from
    * `resources/<app>/client.js`, the `WebApp` folder named for the app) and the JVM side of
    * `shared`.
    */
  def server(app: String, client: Project, shared: CrossProject*): Project =
    shared.foldLeft(server(app))((p, s) => p.dependsOn(ClasspathDependency(LocalProject(s.jvm.id), None))).settings(serves(client -> s"$app/client.js"))

  /** `apps/<app>/client`: the app's page in the browser, an ES module served by its server, on
    * Laminar (with Animus and Waypoint) and platform/client, with the browser side of `shared`.
    */
  def client(app: String, shared: CrossProject*): Project =
    shared.foldLeft(browser(s"${app}Client", s"apps/$app/client").dependsOn(LocalProject("platformClient")))((p, s) => p.dependsOn(ClasspathDependency(LocalProject(s.js.id), None)))
      .settings(
        scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
        libraryDependencies ++= Seq(Deps.scalajsDom, Deps.laminar, Deps.animus, Deps.waypoint),
      )

  /** `apps/<app>/e2e`: Playwright driving the app's real server (and its tests' helpers, such
    * as `TestDatabase`), with platform/testkit's `LocalServer` and `Chromium`. Alone:
    * `sbt <app>E2e/test`.
    */
  def e2e(app: String, server: Project): Project =
    Project(s"${app}E2e", file(s"apps/$app/e2e"))
      .dependsOn(LocalProject(server.id) % "compile->compile;test->test", LocalProject("platformTestkit") % Test)
      .settings(libraryDependencies += Deps.playwright % Test, Test / fork := true, retestsWhenServedFilesChange(LocalProject(server.id)))

  /** Another Scala.js entry point of an app, such as OpenSpaces' agent view. */
  def browser(id: String, dir: String): Project =
    Project(id, file(dir))
      .enablePlugins(ScalaJSPlugin)
      .settings(scalaJSUseMainModuleInitializer := true)

  /** `apps/<app>/shared`: code the server and the browser share, with platform/text, ZIO HTTP's
    * endpoints, ZIO Schema and neotype on both sides.
    */
  def shared(app: String): CrossProject =
    CrossProject(s"${app}Shared", file(s"apps/$app/shared"))(JSPlatform, JVMPlatform)
      .crossType(CrossType.Full)
      .build()
      .jvmConfigure(_.dependsOn(LocalProject("platformTextJVM")))
      .jsConfigure(_.dependsOn(LocalProject("platformTextJS")))
      // The cross-project plugin names it after its id; keep the folder-based name (and jar name).
      .settings(
        name := s"$app-shared",
        libraryDependencies ++= Seq(
          Deps.zioHttp, Deps.zioSchema, Deps.zioSchemaJson, Deps.zioSchemaDerivation,
          Deps.neotype, Deps.neotypeZioJson, Deps.neotypeZioSchema,
        ),
      )
      .jsSettings(scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)))

  /** Plain code the server and the browser share, outside any app (platform/text, platform/cookbook): `shared/`,
    * `jvm/` and `js/` under `dir`, with nothing beyond the build's defaults.
    */
  def sharedLibrary(lib: String, dir: File): CrossProject =
    CrossProject(s"platform${lib.capitalize}", dir)(JSPlatform, JVMPlatform)
      .crossType(CrossType.Full)
      .build()
      .settings(name := s"platform-$lib")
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
