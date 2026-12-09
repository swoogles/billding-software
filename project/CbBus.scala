import sbt.*
import sbt.Keys.*

/** cb-bus's offline manifest: the list of files its service worker keeps, and a cache name that
  * changes whenever any of them (or the code behind them) does.
  *
  * Each release installs into its own cache, so a failed download can't damage the working
  * release, and the page offers "Update app" once the new one is ready. The version is a hash of
  * the source inputs, not of the built bundles, so it is the same on every machine that builds the
  * same commit.
  */
object CbBus {
  /** Where the bundle is served; also its path under `resources/cbbus/`. */
  val BundlePath = "compiledJavascript/main.js"

  def offlineManifest: Def.Initialize[Task[Seq[File]]] = Def.task {
    val app       = (ThisBuild / baseDirectory).value / "apps" / "cbbus"
    val resources = app / "server" / "src" / "main" / "resources" / "cbbus"
    val out       = (Compile / sourceManaged).value / "todo" / "OfflineManifest.scala"
    Def.uncached(write(app, resources, out))
  }

  private def write(app: File, resources: File, out: File): Seq[File] = {
    val assets = Seq(resources / "index.html", resources / "manifest.webmanifest", resources / "favicon.ico",
      resources / "javascript" / "long-press-event.min.js") ++
      (resources / "styling" ** "*.css").get() ++
      (resources / "glyphicons" ** "*.svg").get() ++
      (resources / "images" ** "*.png").get()
    val sources = Seq("common", "client", "serviceworker").flatMap(m => (app / m / "src" / "main" / "scala" ** "*.scala").get())
    val inputs  = (assets ++ sources).sortBy(_.getPath)
    val digest  = java.security.MessageDigest.getInstance("SHA-256")
    inputs.foreach { f =>
      digest.update(IO.relativize(app, f).get.getBytes("UTF-8"))
      digest.update(IO.readBytes(f))
    }
    val version = digest.digest().map(b => f"${b & 0xff}%02x").mkString.take(20)
    val paths   = (s"/$BundlePath" +: assets.map(f => "/" + IO.relativize(resources, f).get)).sorted
    val content =
      s"""package todo
         |
         |object OfflineManifest {
         |  val cacheName = "cb-bus-shell-$version"
         |  val assets: List[String] = List(${paths.map(p => "\"" + p + "\"").mkString(",\n    ")})
         |}
         |""".stripMargin
    if (!out.exists || IO.read(out) != content) IO.write(out, content)
    Seq(out)
  }
}
