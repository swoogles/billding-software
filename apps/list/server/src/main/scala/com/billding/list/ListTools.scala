package com.billding.list

import com.billding.list.Api.*
import com.billding.platform.hosting.AppTool
import com.billding.platform.hosting.AppTool.Field
import zio.*
import zio.http.*
import zio.json.*

/** List's Claude tools (`list_get_items`, `list_add_items` on the root MCP). Both go through the
  * List API as the signed-in member, so an add from Claude is the same add as one typed on a
  * phone: same parsing, same merging, and open List pages refresh at once.
  */
object ListTools:
  /** One row as Claude reads it: only what's there. */
  private final case class ToolRow(
    displayText: String, amountText: Option[String], checked: Boolean, note: Option[String],
    sources: Option[List[String]], addedBy: Option[String],
  ) derives JsonEncoder
  private final case class ToolSection(name: String, rows: List[ToolRow]) derives JsonEncoder
  private final case class ToolView(list: String, open: Int, shopping: Option[String], sections: List[ToolSection], url: String) derives JsonEncoder
  private final case class Added(list: String, added: List[String], open: Int, url: String) derives JsonEncoder

  private def some(s: String) = Option(s).map(_.trim).filter(_.nonEmpty)

  private def url(base: String, list: ListSummary) = if list.groceries then s"$base/" else s"$base/lists/${list.id}"

  private def compact(base: String, v: ListView): ToolView =
    ToolView(v.list.name, v.list.open, v.trip.map(t => t.store.getOrElse("a store")),
      v.sections.filter(_.rows.nonEmpty).map(s => ToolSection(s.name, s.rows.map(r =>
        ToolRow(r.name, some(r.amountText), r.checked, some(r.note), Option(r.sources).filter(_.nonEmpty), some(r.addedBy))
      ))), url(base, v.list))

  private val listField = Field("list", "List name, e.g. Costco. Omit for Groceries.", "Groceries", optional = true)

  /** The open list with this name (or id), Groceries when none is given. */
  private def find(ctx: AppTool.Context, name: Option[String]): IO[String, ListSummary] =
    ctx.json[List[ListSummary]](Request.get(URL.root / "api" / "lists")).flatMap { all =>
      val open = all.filterNot(_.archived)
      name.map(_.trim).filter(_.nonEmpty) match
        case None => ZIO.fromOption(open.find(_.groceries)).orElseFail("Groceries isn't there.")
        case Some(n) =>
          ZIO.fromOption(open.find(l => l.name.equalsIgnoreCase(n) || l.id == n))
            .orElseFail(s"No list named \"$n\". The lists are: ${open.map(_.name).mkString(", ")}.")
    }

  private val RequestId = "[A-Za-z0-9_-]{1,40}"

  val all = List(
    AppTool("get_items", "What's on a family shopping list now (Groceries unless another list is named): sections in store order, each row with its amount, note, the recipes it's for, who added it and whether it's checked off.",
      List(listField)) { (ctx, args) =>
      for
        list <- find(ctx, args.get("list"))
        view <- ctx.json[ListView](Request.get(URL.root / "api" / "lists" / list.id))
      yield compact(ctx.base, view).toJson
    },
    AppTool("add_items", "Add items to a family shopping list (Groceries unless another list is named) as the signed-in member, only when the user asks. Amounts go in the text (\"2 cups flour\"); an item already there gets the amount added. Pass a new requestId per request: retrying with the same one adds nothing twice.",
      List(
        Field("text", "What to add, as typed: commas or new lines part the items. Give this or items.", "2 lb ground beef, tortillas, 1 onion", optional = true),
        Field("items", "What to add, one item per entry. Give this or text.", "2 lb ground beef\ntortillas", optional = true, kind = Field.Kind.Strings),
        listField,
        Field("requestId", "Any id for this request (letters, digits, - and _), the same on a retry.", "tacos-2026-12-21", optional = true),
      ),
      writes = true) { (ctx, args) =>
      val texts = (args.get("text"), args.get("items")) match
        case (Some(t), None) => Right(Api.split(t))
        case (None, Some(i)) => Right(i.split("\n").toList.map(_.trim).filter(_.nonEmpty))
        case _               => Left("Give either text or items.")
      for
        pieces <- ZIO.fromEither(texts).map(_.map(_.take(MaxText)))
        _      <- ZIO.fail("Nothing to add.").when(pieces.isEmpty)
        _      <- ZIO.fail(s"Add at most $MaxPieces items at once.").when(pieces.size > MaxPieces)
        prefix <- args.get("requestId") match
                    case Some(id) if id.matches(RequestId) => ZIO.succeed(s"c-$id")
                    case Some(_) => ZIO.fail("requestId may only use letters, digits, - and _ (up to 40).")
                    case None    => Random.nextUUID.map(u => s"c-$u")
        list   <- find(ctx, args.get("list"))
        body    = AddItems(pieces.zipWithIndex.map((t, i) => Piece(s"$prefix-$i", t)))
        view   <- ctx.json[ListView](Request.post(URL.root / "api" / "lists" / list.id / "items", Body.fromString(body.toJson)))
      yield Added(view.list.name, pieces, view.list.open, url(ctx.base, view.list)).toJson
    },
  )
