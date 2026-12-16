package com.billding.platform.hosting

import java.time.format.DateTimeFormatter
import zio.*
import zio.logging.{ConsoleLoggerConfig, LogFormat, consoleJsonLogger}
import zio.logging.LogFormat.*

/** One JSON line per log entry, with request annotations (app, host, path, stage, ...) as a field, so
  * `fly logs` alone is enough to tell which app failed and why.
  */
object HostLogging:
  private val format =
    label("timestamp", LogFormat.timestamp(DateTimeFormatter.ofPattern("MM-dd HH:mm:ss"))) |-|
      label("level", LogFormat.level) |-|
      label("message", quoted(line)) |-|
      LogFormat.annotations(Set("arguments")) |-| // MCP arguments may contain private check-ins or quotes.
      label("cause", LogFormat.cause)

  val bootstrap: ZLayer[ZIOAppArgs, Any, Any] =
    Runtime.removeDefaultLoggers >>> consoleJsonLogger(ConsoleLoggerConfig.default.copy(format = format))
