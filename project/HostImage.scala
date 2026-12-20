import sbt.*
import sbt.Keys.*
import com.typesafe.sbt.packager.Keys.*
import com.typesafe.sbt.packager.archetypes.JavaAppPackaging
import com.typesafe.sbt.packager.archetypes.scripts.AshScriptPlugin
import com.typesafe.sbt.packager.docker.{Cmd, DockerPermissionStrategy, DockerPlugin}
import com.typesafe.sbt.packager.docker.DockerPlugin.autoImport.{Docker, dockerGroupLayers, dockerPermissionStrategy}
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*

/** The production image of the host, built by sbt-native-packager: `sbt release` (deployed by
  * tools/deploy.sh). Third-party jars, then the platform and host, then each app's own jars are
  * separate layers, so a deploy pushes only what changed.
  */
object HostImage extends AutoPlugin {
  override def requires = JavaAppPackaging && AshScriptPlugin && DockerPlugin

  /** The commit being built, for the image tag and GIT_SHA. */
  lazy val gitSha: String =
    scala.util.Try(scala.sys.process.Process("git rev-parse HEAD").!!.trim).getOrElse("dev")

  override def globalSettings =
    // The optimized bundles (Scala.js's FullOptStage) in the image. Everything else (run, test)
    // uses the fast link; each stage's links are cached apart, so switching costs nothing.
    addCommandAlias("release", "set Global / scalaJSStage := FullOptStage; host / Docker / publishLocal") ++
    // Fly's builder (the Dockerfile sets FLY_IMAGE_BUILD): the optimized bundles, linked one at a
    // time so they don't all need their peak memory at once on its 3 GB. Set here, not with `set`
    // on the command line, which reloads all 70k settings (~7 s each).
    (if (sys.env.contains("FLY_IMAGE_BUILD")) Seq(
      scalaJSStage := FullOptStage,
      concurrentRestrictions += Tags.limit(ScalaJSTags.Link, 1),
    ) else Nil)

  override def projectSettings = Seq(
    Docker / packageName     := "billding-software",
    Docker / version         := gitSha,
    dockerUpdateLatest       := true,
    dockerBaseImage          := "eclipse-temurin:21-jre",
    dockerExposedPorts       := Seq(8080),
    // Each app's own jars (com.billding.<app>-…, every folder under apps/) in a layer of its own,
    // after the packager's third-party layer and its platform-and-host layer.
    dockerGroupLayers := {
      val apps = Option(((LocalRootProject / baseDirectory).value / "apps").listFiles()).toList.flatten
        .filter(_.isDirectory).map(_.getName).sorted
      def app(path: String) = apps.indexWhere(a => path.contains(s"/lib/com.billding.$a-"))
      val byApp: PartialFunction[(xsbti.HashedVirtualFileRef, String), Int] = {
        case (_, path) if app(path) >= 0 => 10 + app(path)
      }
      byApp.orElse(dockerGroupLayers.value)
    },
    // Fly runs amd64 machines, whatever builds the image.
    dockerBuildOptions       ++= Seq("--platform", "linux/amd64"),
    // Root: Fly's /data volume (DistributedDiscussion's audio, Sayings) is root-owned.
    dockerPermissionStrategy := DockerPermissionStrategy.None,
    Docker / daemonUserUid   := None,
    Docker / daemonUser      := "root",
    dockerEnvVars            := Map(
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
  )
}
