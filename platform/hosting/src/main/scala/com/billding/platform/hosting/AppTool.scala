package com.billding.platform.hosting

import zio.IO
import zio.http.{Body, Header, MediaType, Method, Request, URL}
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
final class AppTool private (
  val name: String, val description: String, val fields: List[AppTool.Field], val writes: Boolean,
  val view: Option[String], val permission: Option[String],
  /** The result as JSON text, which the model reads (and a view gets as `structuredContent`). */
  val run: (AppTool.Context, Map[String, String]) => IO[String, String],
)

object AppTool:
  /** A tool whose `run` answers with any value that has a JSON encoder (a case class that
    * `derives JsonEncoder`, a `Map`, an `Option`, a `Json` from another server); the tool writes
    * it as JSON, so tools never call `.toJson` themselves.
    */
  def apply[A: JsonEncoder](
    name: String, description: String, fields: List[Field] = Nil, writes: Boolean = false,
    view: Option[String] = None, permission: Option[String] = None,
  )(run: (Context, Map[String, String]) => IO[String, A]): AppTool =
    new AppTool(name, description, fields, writes, view, permission, (ctx, args) => run(ctx, args).map(_.toJson))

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

    /** `ctx.post[Answer](url, body)`: sends `body` as JSON and reads the app's answer as `Answer`. */
    def post[A]: Send[A] = Send(Method.POST)
    def put[A]: Send[A]  = Send(Method.PUT)

    final class Send[A] private[Context] (method: Method):
      def apply[B: JsonEncoder](url: URL, body: B)(using JsonDecoder[A]): IO[String, A] =
        json[A](Request(method = method, url = url, body = Body.fromString(body.toJson))
          .addHeader(Header.ContentType(MediaType.application.json)))
