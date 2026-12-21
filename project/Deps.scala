import sbt.*

/** Every library version in the repo lives here, so one bump reaches every app.
  *
  * `%%` resolves per project under sbt 2: a Scala.js project gets the `_sjs1_3` artifact and a JVM
  * project the `_3` one, so the same ModuleID works on both platforms.
  */
object Deps {
  // 3.10.x is blocked: ZIO 2.1.23's tracer macro (the Scala.js pin below) fails to compile under
  // it ("Macro expansion ... does not conform to ... Tracer.instance.Type"). Newer ZIO compiles
  // fine, so lifting the zio-http browser-client workaround unblocks the Scala bump.
  val scala = "3.9.0"

  object V {
    val zio          = "2.1.27"
    // Scala.js only: zio-http's browser client breaks on ZIO 2.1.24 through 2.1.27 (see build.sbt).
    val zioJs        = sys.props.getOrElse("jsZio", "2.1.23")
    val zioHttp      = "3.12.0"
    val zioJson      = "1.1.0"
    val zioSchema    = "1.9.2"
    val zioLogging   = "2.5.3"
    val zioDirect    = "1.0.0-RC7"
    val zioHttpMcp   = "0.16.2"
    val neotype      = "0.7.2"
    val scalajsDom   = "2.8.1"
    val laminar      = "17.2.0"
    val laminext     = "0.17.1"
    val animus       = "0.6.8"
    val waypoint     = "9.0.0"
    val javaTimeJs   = "2.6.0"
    val magnum       = "1.3.0"
    val postgres     = "42.7.4"
    val hikari       = "6.2.1"
    val flyway       = "10.21.0"
    val playwright   = "1.49.0"
    val angusMail    = "2.0.5"
    val llm4s        = "1.1.0"
    val jsoup        = "1.24.1"
    val pdfbox       = "3.0.8"
    val ical4j       = "4.5.1"
    val squants      = "1.8.3"
    val scalatest    = "3.2.20"
  }

  val zio                 = "dev.zio" %% "zio"                   % V.zio
  val zioTest             = "dev.zio" %% "zio-test"              % V.zio
  val zioTestSbt          = "dev.zio" %% "zio-test-sbt"          % V.zio
  val zioHttp             = "dev.zio" %% "zio-http"              % V.zioHttp
  val zioHttpTestkit      = "dev.zio" %% "zio-http-testkit"      % V.zioHttp
  val zioJson             = "dev.zio" %% "zio-json"              % V.zioJson
  val zioSchema           = "dev.zio" %% "zio-schema"            % V.zioSchema
  val zioSchemaJson       = "dev.zio" %% "zio-schema-json"       % V.zioSchema
  val zioSchemaDerivation = "dev.zio" %% "zio-schema-derivation" % V.zioSchema
  val zioLogging          = "dev.zio" %% "zio-logging"           % V.zioLogging
  val zioDirect           = "dev.zio" %% "zio-direct"            % V.zioDirect
  val zioHttpMcp          = "com.jamesward" %% "zio-http-mcp"    % V.zioHttpMcp

  val neotype          = "io.github.kitlangton" %% "neotype"            % V.neotype
  val neotypeZioJson   = "io.github.kitlangton" %% "neotype-zio-json"   % V.neotype
  val neotypeZioSchema = "io.github.kitlangton" %% "neotype-zio-schema" % V.neotype

  val scalajsDom = "org.scala-js"         %% "scalajs-dom" % V.scalajsDom
  val laminar    = "com.raquo"            %% "laminar"     % V.laminar
  val laminextWs = "dev.laminext"         %% "websocket"   % V.laminext
  val animus     = "io.github.kitlangton" %% "animus"      % V.animus
  /** Laminar's URL router (cb-bus). */
  val waypoint   = "com.raquo"            %% "waypoint"    % V.waypoint
  /** java.time in the browser, with the time zone database (cb-bus runs on Mountain Time). */
  val javaTimeJs     = "io.github.cquiroz" %% "scala-java-time"      % V.javaTimeJs
  val javaTimeJsTzdb = "io.github.cquiroz" %% "scala-java-time-tzdb" % V.javaTimeJs

  val magnum         = "com.augustnagro" %% "magnum"                    % V.magnum
  val postgres       = "org.postgresql"   % "postgresql"                % V.postgres
  val hikari         = "com.zaxxer"       % "HikariCP"                  % V.hikari
  val flyway         = "org.flywaydb"     % "flyway-core"               % V.flyway
  val flywayPostgres = "org.flywaydb"     % "flyway-database-postgresql" % V.flyway

  val playwright = "com.microsoft.playwright" % "playwright" % V.playwright

  /** llm4s: one client for every LLM vendor (platform/llm). Add a vendor's module to add the vendor. */
  val llm4sCore      = "org.llm4s" %% "llm4s-core"              % V.llm4s
  val llm4sAnthropic = "org.llm4s" %% "llm4s-anthropic"         % V.llm4s
  /** Typed replies: `derives SchemaOf` on a case class becomes the JSON schema the model must answer in. */
  val llm4sSchema    = "org.llm4s" %% "llm4s-schema-derivation" % V.llm4s

  /** Physical quantities with units (Embouteillage's speeds, distances and times). */
  val squants = "org.typelevel" %% "squants" % V.squants

  /** Embouteillage's physics tests (about a thousand matchers, kept rather than rewritten). */
  val scalatest = "org.scalatest" %% "scalatest" % V.scalatest

  /** HTML parsing, for recipe pages. */
  val jsoup = "org.jsoup" % "jsoup" % V.jsoup
  val pdfbox = "org.apache.pdfbox" % "pdfbox" % V.pdfbox
  /** Reads iCal feeds, repeating events included (TRMNL's calendar). */
  val ical4j = "org.mnode.ical4j" % "ical4j" % V.ical4j

  /** Jakarta Mail (SMTP), for the auth server's sign-in emails. */
  val angusMail = "org.eclipse.angus" % "angus-mail" % V.angusMail
}
