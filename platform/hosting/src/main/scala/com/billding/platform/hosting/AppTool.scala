package com.billding.platform.hosting

import zio.IO
import zio.http.Request
import zio.json.*

/** App-owned operations. The host supplies an app-local, authenticated request runner.
  * Only the declared fields are accepted. Never pass an input URL to the runner.
  *
  * @param writes     the tool always changes data: it is offered only to a connection whose person
  *                   ticked its write permission on the consent page.
  * @param view       the name of one of the app's [[AppView]]s to render the result. The result must
  *                   then be a JSON object: hosts that render views pass it to the view as
  *                   `structuredContent`, and the model still reads it as text.
  * @param permission the consent key (a root tool name, e.g. `list_add_items`) that this tool's
  *                   writes need, when it isn't the tool's own root name. With `writes = false` the
  *                   tool is offered to everyone and reads, but may write (send anything but GET)
  *                   only when the connection holds that permission: see [[AppTool.Context.mayWrite]].
  */
final case class AppTool(
  name: String, description: String, fields: List[AppTool.Field] = Nil, writes: Boolean = false,
  view: Option[String] = None, permission: Option[String] = None,
)(val run: (AppTool.Context, Map[String, String]) => IO[String, String])

object AppTool:
  /** One input. Every value reaches `run` as a string: a `Strings` field's items joined with new
    * lines, a `Flag` as "true" or "false". The `example` is written the same way.
    */
  final case class Field(name: String, description: String, example: String, optional: Boolean = false, kind: Field.Kind = Field.Kind.Text)
  object Field:
    enum Kind:
      case Text, Strings, Flag

  /** @param mayWrite whether this call may change data (the tool writes, or the connection holds
    *                 its `permission`); without it the runner refuses anything but GET.
    */
  final case class Context(base: String, request: Request => IO[String, String], mayWrite: Boolean = false):
    def json[A: JsonDecoder](req: Request): IO[String, A] =
      request(req).flatMap(body => zio.ZIO.fromEither(body.fromJson[A]).mapError(_ => "Unexpected app response."))
