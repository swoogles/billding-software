package com.billding.host

import com.billding.cookbook.Ingredient
import com.billding.feasts.{Api as FeastsApi, FeastsApp, RecipeDraft, RecipeStore}
import com.billding.list.{Groceries, ListApi, ListApp, ListStore}
import com.billding.list.Api.Changed
import com.billding.platform.auth.*
import com.billding.platform.testkit.TestDatabase
import com.billding.platform.hosting.*
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

/** "Add what we need for tacos", as Claude does it on the root MCP: feasts_list_recipes, then
  * feasts_prepare_groceries with add=true, and the ingredients are on List's Groceries. Feasts and
  * List run on their own test databases, wired as the host wires them, behind the real gate.
  */
object GroceriesFromClaudeSpec extends ZIOSpecDefault:
  private val withDb = if TestDatabase.available then TestAspect.identity else TestAspect.ignore

  private val config = HostConfig(8080, "localhost")
  private val ana    = "ana@example.com"
  private val apps   = List[HostedApp](FeastsApp, ListApp)

  private val tacos = RecipeDraft("Tacos", ingredients = List(
    Ingredient("t1", "ground beef", Some(1), Some("lb")),
    Ingredient("t2", "corn tortillas", Some(12)),
    Ingredient("t3", "salt", onList = false),
    Ingredient("t4", "lime", Some(2)),
  ))

  private def rpc(method: String, params: String = "{}") =
    Request.post(URL.root / "mcp", Body.fromString(s"""{"jsonrpc":"2.0","id":1,"method":"$method","params":$params}"""))
      .addHeader(Header.ContentType(MediaType.application.json))
      .addHeader(Header.Accept(MediaType.application.json, MediaType.text.`event-stream`))
      .addHeader("MCP-Protocol-Version", "2025-11-25")

  private def call(name: String, args: String) = rpc("tools/call", s"""{"name":"$name","arguments":$args}""")

  /** A tool call's text, or "error: <text>" when the tool refused. */
  private def text(body: String): String =
    val result = body.fromJson[Json.Obj].toOption.flatMap(_.get("result")).flatMap(_.asObject)
    val content = result.flatMap(_.get("content")).flatMap(_.asArray).flatMap(_.headOption).flatMap(_.asObject)
      .flatMap(_.get("text")).flatMap(_.asString).getOrElse(body)
    if result.flatMap(_.get("isError")).contains(Json.Bool(true)) then s"error: $content" else content

  private def world = for
    feastsDb <- TestDatabase.pool(FeastsApp.Schema)
    listDb   <- TestDatabase.pool(ListApp.Schema)
    store     = ListStore(listDb)
    _        <- store.ensureGroceries
    live     <- LiveUpdates.make[String, Changed]
    recipes   = RecipeStore(feastsDb)
    tacosId  <- recipes.create(tacos, ana)
    routes    = Map[String, Routes[Any, Response]](
                  FeastsApp.name -> FeastsApi(recipes, None, ZIO.some(Groceries(store, live))).routes,
                  ListApp.name   -> ListApi(store, live).routes,
                )
    grants   <- GrantStore.inMemory(Map(ana -> Set("group:family")))
    ids      <- IdentityStore.inMemory()
    client   <- Client.default.build.map(_.get[Client])
    options   = AuthConfig(Array.fill(32)(3.toByte), Set.empty, None, None, devLogin = true)
    core     <- CentralAuth.make(config, options, grants, ids, client, apps :+ Launcher.registration)
    gate      = AuthGate(core)
    launcher  = Launcher(core, config, apps)
    servers   = gate.mcpRoutes(config, (launcher: HostedApp, Routes.empty: Routes[Any, Response]) :: apps.map(a => a -> routes(a.name)))
    now      <- core.now
    root      = config.publicUrl("")
    rootRoutes = gate.protect(launcher, root, servers(launcher.name))
    as        = (writes: Option[Set[String]]) => (req: Request) =>
                  val token = core.signer.sign(Purpose.Access, McpGrant(ana, "test", root + "/mcp", None, now + 60, writes))
                  rootRoutes.runZIO(req.addHeader(Header.Authorization.Bearer(token))).flatMap(_.body.asString)
    feastsUrl = config.publicUrl(FeastsApp.subdomain)
    direct    = (writes: Option[Set[String]]) => (req: Request) =>
                  val token = core.signer.sign(Purpose.Access, McpGrant(ana, "test", feastsUrl + "/mcp", None, now + 60, writes))
                  gate.protect(FeastsApp, feastsUrl, servers(FeastsApp.name))
                    .runZIO(req.addHeader(Header.Authorization.Bearer(token))).flatMap(_.body.asString)
  yield (as(Some(Set("list_add_items"))), as(None), direct(Some(Set("list_add_items"))), store, tacosId)

  private def groceries(store: ListStore) =
    store.view("groceries", ana).map(_.toList.flatMap(_.sections.flatMap(_.rows)).map(r => r.name -> r.amountText))

  def spec = suite("Groceries from Claude")(
    test("add what we need for tacos: list_recipes, prepare_groceries add=true, on Groceries as the recipe's") {
      ZIO.scoped(world.flatMap { (writer, _, _, store, tacosId) =>
        for
          listed    <- writer(rpc("tools/list"))
          recipes   <- writer(call("feasts_list_recipes", "{}")).map(text)
          id         = recipes.fromJson[List[Json.Obj]].toOption.toList.flatten
                         .find(_.get("title").contains(Json.Str("Tacos"))).flatMap(_.get("id")).flatMap(_.asString)
          prepared  <- writer(call("feasts_prepare_groceries", s"""{"id":"${id.getOrElse("")}"}""")).map(text)
          before    <- groceries(store)
          added     <- writer(call("feasts_prepare_groceries", s"""{"id":"${id.getOrElse("")}","add":true}""")).map(text)
          after     <- groceries(store)
          recipeRow <- store.view("groceries", ana).map(_.toList.flatMap(_.sections.flatMap(_.rows)).find(_.name.contains("beef")))
          items     <- writer(call("list_get_items", "{}")).map(text)
        yield assertTrue(
          listed.contains("list_add_items"), listed.contains("list_get_items"), listed.contains("feasts_prepare_groceries"),
          id.contains(tacosId),
          prepared.contains("\"added\":false"), prepared.contains("add=true"), before.isEmpty,
          added.contains("\"added\":true"),
          after.map(_._1).exists(_.contains("beef")), after.map(_._1).exists(_.contains("tortilla")),
          after.map(_._1).exists(_.contains("lime")), !after.map(_._1).exists(_.contains("salt")),
          // Feasts' source, so Remove and Undo for the recipe still work.
          recipeRow.exists(_.recipes.exists(_.id == tacosId)), recipeRow.exists(_.sources.contains("Tacos")),
          items.contains("\"displayText\""), items.contains("beef"), items.contains("Tacos"), items.contains("\"list\":\"Groceries\""),
        )
      })
    },
    test("without Add to family lists: add=true refuses, list_add_items is neither offered nor callable") {
      ZIO.scoped(world.flatMap { (_, reader, _, store, tacosId) =>
        for
          listed   <- reader(rpc("tools/list"))
          refused  <- reader(call("feasts_prepare_groceries", s"""{"id":"$tacosId","add":true}""")).map(text)
          blocked  <- reader(call("list_add_items", """{"text":"milk"}""")).map(text)
          prepared <- reader(call("feasts_prepare_groceries", s"""{"id":"$tacosId"}""")).map(text)
          rows     <- groceries(store)
        yield assertTrue(!listed.contains("list_add_items"), listed.contains("list_get_items"),
          refused.startsWith("error:"), refused.contains("Add to family lists"),
          blocked.startsWith("error:"), blocked.contains("unavailable"),
          prepared.contains("Add to Groceries button"), rows.isEmpty)
      })
    },
    test("list_add_items: text or items, retries with a requestId add once, other lists by name, unknown names listed") {
      ZIO.scoped(world.flatMap { (writer, _, direct, store, tacosId) =>
        for
          first   <- writer(call("list_add_items", """{"text":"2 cups flour, eggs\nmilk","requestId":"r1"}""")).map(text)
          again   <- writer(call("list_add_items", """{"text":"2 cups flour, eggs\nmilk","requestId":"r1"}""")).map(text)
          items   <- writer(call("list_add_items", """{"items":["bananas, ripe","3 lemons"]}""")).map(text)
          both    <- writer(call("list_add_items", """{"text":"a","items":["b"]}""")).map(text)
          unknown <- writer(call("list_add_items", """{"text":"nails","list":"Hardware"}""")).map(text)
          _       <- store.createList("hw", "Hardware")
          other   <- writer(call("list_add_items", """{"text":"nails","list":"hardware"}""")).map(text)
          onHw    <- writer(call("list_get_items", """{"list":"Hardware"}""")).map(text)
          rows    <- groceries(store)
          // The direct Feasts endpoint offers the same permission for its own add.
          viaFeasts <- direct(call("prepare_groceries", s"""{"id":"$tacosId","add":true}""")).map(text)
        yield assertTrue(
          first.contains("\"added\":[\"2 cups flour\",\"eggs\",\"milk\"]"), again.contains("\"list\":\"Groceries\""),
          rows.count(_._1 == "flour") == 1, rows.find(_._1 == "flour").exists(_._2.contains("2")),
          !rows.find(_._1 == "flour").exists(_._2.contains("4")),
          items.contains("bananas, ripe"), rows.exists(_._1.contains("banana")), rows.exists(_._1.contains("lemon")),
          both.startsWith("error:"), unknown.startsWith("error:"), unknown.contains("Groceries"),
          other.contains("\"list\":\"Hardware\""), onHw.contains("nails"), !rows.exists(_._1.contains("nail")),
          viaFeasts.contains("\"added\":true"),
        )
      })
    },
  ) @@ withDb @@ TestAspect.sequential
