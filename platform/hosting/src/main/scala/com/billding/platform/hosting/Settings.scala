package com.billding.platform.hosting

import zio.*

import java.util.concurrent.ConcurrentHashMap

/** An app's settings (`AppContext.env`), checked as the app reads them: the first read of each
  * variable notes anything that looks like a pasting mistake, and the host logs it by the
  * variable's NAME only (never its value, which may be a secret), one structured warning each, so
  * a bad deploy can be diagnosed from `fly logs` alone. Values are returned as they are; apps trim
  * what they read. Every app gets this, for every setting it reads (DATABASE_URL included).
  */
object Settings:

  /** What looks wrong with a value, if anything. Pure, so it can be tested. */
  def problems(value: String): List[String] =
    List(
      Option.when(value.isEmpty)("empty"),
      Option.when(value.nonEmpty && value != value.trim)("leading or trailing whitespace"),
      Option.when(value.trim.matches("^[\"'].*[\"']$"))("wrapped in quotes"),
      Option.when(value.contains('\r'))("contains a carriage return"),
    ).flatten

  /** `env`, noting each variable's problems the first time the app reads it; the host logs them
    * ([[Checked.logProblems]]) once the app has started, through its own logger.
    */
  def checked(app: String, env: Map[String, String]): Checked =
    Checked(app, env, ConcurrentHashMap.newKeySet[String](), java.util.concurrent.ConcurrentLinkedQueue[(String, String)]())

  final class Checked private[Settings] (
      app: String,
      underlying: Map[String, String],
      seen: java.util.Set[String],
      found: java.util.Queue[(String, String)],
  ) extends Map[String, String]:
    def get(key: String): Option[String] =
      val value = underlying.get(key)
      if seen.add(key) then value.foreach(v => problems(v).foreach(p => found.add(key -> p)))
      value
    def iterator: Iterator[(String, String)]                       = underlying.iterator
    def removed(key: String): Map[String, String]                  = Checked(app, underlying.removed(key), seen, found)
    def updated[V1 >: String](key: String, v: V1): Map[String, V1] = underlying.updated(key, v)

    /** Logs, and forgets, what the reads so far found: one warning per variable and problem. */
    def logProblems: UIO[Unit] =
      ZIO.succeed(Iterator.continually(found.poll()).takeWhile(_ != null).toList).flatMap(ZIO.foreachDiscard(_) { (name, problem) =>
        ZIO.logWarning(s"$app setting $name: $problem")
          @@ ZIOAspect.annotated("stage" -> s"$app-config", "app" -> app, "config_var" -> name, "problem" -> problem)
      })
