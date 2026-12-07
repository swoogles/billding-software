package co.wtf.openspaces

import zio.*

/** Startup sanity check of secrets and settings. Logs problems by variable NAME only (never the
  * value), one structured line each, so a bad deploy can be diagnosed from `fly logs` alone.
  */
object ConfigCheck:

  /** What looks wrong with a value, if anything. Pure, so it can be tested. */
  def problems(name: String, value: String): List[String] =
    List(
      Option.when(value.isEmpty)("empty"),
      Option.when(value.nonEmpty && value != value.trim)("leading or trailing whitespace (it is trimmed when read, but fix deploy.env)"),
      Option.when(value.trim.matches("^[\"'].*[\"']$"))("wrapped in quotes"),
      Option.when(value.contains('\r'))("contains a carriage return"),
      expectedLength.get(name).flatMap { case (min, max, hint) =>
        val n = value.trim.length
        Option.when(n < min || n > max)(s"length $n, expected $hint")
      },
    ).flatten

  private val expectedLength: Map[String, (Int, Int, String)] = Map(
  )

  private val checked = List(
    "DATABASE_URL", "APP_BASE_URL",
    "ADMIN_USERS", "SLACK_BOT_TOKEN", "SLACK_CLIENT_ID", "SLACK_CLIENT_SECRET",
  )

  /** Read an env var with surrounding whitespace removed (pasted secrets often carry some). */
  def env(name: String): UIO[Option[String]] =
    zio.System.env(name).orElseSucceed(None).map(_.map(_.trim))

  val logProblems: UIO[Unit] =
    ZIO.foreachDiscard(checked) { name =>
      zio.System.env(name).orElseSucceed(None).flatMap {
        case None => ZIO.unit
        case Some(value) =>
          ZIO.foreachDiscard(problems(name, value)) { problem =>
            ZIO.logAnnotate(zio.LogAnnotation("config_var", name), zio.LogAnnotation("problem", problem))(ZIO.logWarning("Config problem"))
          }
      }
    } *> ZIO.logInfo("Config check done")
