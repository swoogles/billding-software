package com.billding.platform.hosting

import zio.json.ast.Json

/** An explicit read capability, shared by the app's MCP endpoint and the launcher.
  * Paths are set by the app. An optional id is always a single validated identifier.
  */
final case class AppRead(name: String, description: String, source: AppRead.Source)

object AppRead:
  enum Source:
    case Get(path: String, select: Json => Option[Json])
    case ById(path: String => String)
    case Data(read: () => String)
    case Native

  def get(name: String, description: String, path: String): AppRead =
    AppRead(name, description, Source.Get(path, Some(_)))

  def field(name: String, description: String, path: String, key: String): AppRead =
    AppRead(name, description, Source.Get(path, _.asObject.flatMap(_.get(key))))

  def byId(name: String, description: String)(path: String => String): AppRead =
    AppRead(name, description, Source.ById(path))

  def data(name: String, description: String)(read: => String): AppRead =
    AppRead(name, description, Source.Data(() => read))

  /** A no-argument read on an app's existing MCP server, also subject to its own checks. */
  def native(name: String, description: String): AppRead = AppRead(name, description, Source.Native)
