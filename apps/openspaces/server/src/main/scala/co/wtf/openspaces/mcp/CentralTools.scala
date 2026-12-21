package co.wtf.openspaces.mcp

import com.billding.platform.hosting.AppTool
import com.jamesward.ziohttp.mcp.*
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json

/** OpenSpaces' own MCP tools, offered again through the host's central MCP (`AppTool`), so one
  * connection to billding reaches them alongside every other app's.
  *
  * Nothing is written twice: each tool keeps its name, description and input schema, and a call
  * goes to the app's own `/mcp` as the signed-in caller, where the same checks run (approval,
  * admin-only actions, a facilitator renaming their own topic). AppTool fields are strings, so
  * each argument is turned back into the type its schema asks for.
  *
  * The schedule view, its helpers and the SEP-3415 events stay on the app's own MCP server only.
  */
object CentralTools:

  /** Served centrally another way (AppRead or the view), or not meant for assistants at all. */
  private val notHere = Set("show_schedule", "schedule_state", "live_ticket", "set_chaos")

  def apply(served: Set[String]): List[AppTool] =
    OpenSpacesMcp.server("https://openspaces.invalid").tools.toList
      .map(_.definition)
      .filterNot(d => notHere(d.name.value) || served(d.name.value))
      .map(tool)

  private def tool(definition: ToolDefinition): AppTool =
    val properties = definition.inputSchema.get("properties").flatMap(_.asObject).map(_.fields.toList).getOrElse(Nil)
    val required = definition.inputSchema.get("required").flatMap(_.asArray).toList.flatten.flatMap(_.asString).toSet
    val kinds = properties.map((name, schema) => name -> kindOf(schema)).toMap
    val fields = properties.map { (name, schema) =>
      val about = schema.asObject.flatMap(_.get("description")).flatMap(_.asString).getOrElse(name)
      AppTool.Field(name, about, example(kinds(name)), optional = !required(name))
    }
    val writes = !definition.annotations.flatMap(_.readOnlyHint).contains(true)
    AppTool(definition.name.value, definition.description.getOrElse(definition.name.value), fields, writes) { (ctx, args) =>
      for
        arguments <- ZIO.fromEither(typed(args, kinds))
        body      <- ctx.request(call(definition.name.value, arguments))
        result    <- ZIO.fromEither(answer(body))
      yield result
    }

  private enum Kind:
    case Integer, Number, Bool, Text

  private def kindOf(schema: Json): Kind =
    val obj = schema.asObject
    // Option[A] may come as anyOf [A, null]; take the first concrete type.
    val types = obj.flatMap(_.get("type")).toList.flatMap {
      case Json.Str(t) => List(t)
      case Json.Arr(ts) => ts.toList.flatMap(_.asString)
      case _ => Nil
    } ++ obj.flatMap(_.get("anyOf")).flatMap(_.asArray).toList.flatten
      .flatMap(_.asObject).flatMap(_.get("type")).flatMap(_.asString)
    types.filterNot(_ == "null").headOption match
      case Some("integer") => Kind.Integer
      case Some("number") => Kind.Number
      case Some("boolean") => Kind.Bool
      case _ => Kind.Text

  private def example(kind: Kind): String = kind match
    case Kind.Integer => "1"
    case Kind.Number => "39.74"
    case Kind.Bool => "true"
    case Kind.Text => "text"

  private def typed(args: Map[String, String], kinds: Map[String, Kind]): Either[String, Json.Obj] =
    val converted = args.toList.map { (name, raw) =>
      (kinds.getOrElse(name, Kind.Text) match
        case Kind.Integer => raw.toLongOption.map(n => Json.Num(n)).toRight(s"$name must be a whole number.")
        case Kind.Number => raw.toDoubleOption.map(n => Json.Num(n)).toRight(s"$name must be a number.")
        case Kind.Bool => raw.toLowerCase match
            case "true" => Right(Json.Bool(true))
            case "false" => Right(Json.Bool(false))
            case _ => Left(s"$name must be true or false.")
        case Kind.Text => Right(Json.Str(raw))
      ).map(name -> _)
    }
    converted.collectFirst { case Left(problem) => problem }
      .toLeft(Json.Obj(converted.collect { case Right(pair) => pair }*))

  private def call(name: String, arguments: Json.Obj): Request =
    val body = Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(1), "method" -> Json.Str("tools/call"),
      "params" -> Json.Obj("name" -> Json.Str(name), "arguments" -> arguments))
    Request.post(URL.root / "mcp", Body.fromString(body.toJson))
      .addHeader(Header.ContentType(MediaType.application.json))
      .addHeader(Header.Accept(MediaType.application.json, MediaType.text.`event-stream`))
      .addHeader("MCP-Protocol-Version", "2025-11-25")

  /** The tool's structured result as JSON text, or its own error message. */
  private def answer(body: String): Either[String, String] =
    val result = body.fromJson[Json].toOption.flatMap(_.asObject).flatMap(_.get("result")).flatMap(_.asObject)
    def text = result.flatMap(_.get("content")).flatMap(_.asArray).toList.flatten
      .flatMap(_.asObject).flatMap(_.get("text")).flatMap(_.asString).mkString("\n")
    result match
      case None => Left("OpenSpaces didn't answer.")
      case Some(r) if r.get("isError").contains(Json.Bool(true)) => Left(Some(text).filter(_.nonEmpty).getOrElse("OpenSpaces refused."))
      case Some(r) => Right(r.get("structuredContent").map(_.toJson).getOrElse(text))
