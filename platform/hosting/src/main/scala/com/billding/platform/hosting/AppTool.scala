package com.billding.platform.hosting

import zio.IO
import zio.http.Request
import zio.json.*

/** App-owned operations. The host supplies an app-local, authenticated request runner.
  * Only the declared string fields are accepted. Never pass an input URL to the runner.
  */
final case class AppTool(
  name: String, description: String, fields: List[AppTool.Field] = Nil, writes: Boolean = false,
)(val run: (AppTool.Context, Map[String, String]) => IO[String, String])

object AppTool:
  final case class Field(name: String, description: String, example: String, optional: Boolean = false)
  final case class Context(base: String, request: Request => IO[String, String]):
    def json[A: JsonDecoder](req: Request): IO[String, A] =
      request(req).flatMap(body => zio.ZIO.fromEither(body.fromJson[A]).mapError(_ => "Unexpected app response."))
