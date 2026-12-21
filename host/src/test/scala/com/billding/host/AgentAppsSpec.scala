package com.billding.host

import com.billding.platform.auth.*
import com.billding.platform.hosting.*
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

/** Exercise the build's real app registry without starting production databases or jobs. */
object AgentAppsSpec extends ZIOSpecDefault:
  private val config = HostConfig(8080, "localhost")
  private val apps = AllApps.list.filter(_.listed)
  private val admin = "owner@example.com"

  private def rpc(method: String, params: String = "{}") =
    Request.post(URL.root / "mcp", Body.fromString(s"""{"jsonrpc":"2.0","id":1,"method":"$method","params":$params}"""))
      .addHeader(Header.ContentType(MediaType.application.json))
      .addHeader(Header.Accept(MediaType.application.json, MediaType.text.`event-stream`))
      .addHeader("MCP-Protocol-Version", "2025-11-25")

  def spec = suite("App MCP registry")(
    test("every launcher app has reads and every generated server advertises exactly those reads") {
      val options = AuthConfig(Array.fill(32)(1.toByte), Set(admin), None, None, devLogin = true)
      for
        grants <- GrantStore.inMemory()
        ids <- IdentityStore.inMemory()
        client <- Client.default.build.map(_.get[Client])
        core <- CentralAuth.make(config, options, grants, ids, client, apps :+ Launcher.registration)
        gate = AuthGate(core)
        launcher = Launcher(core, config, apps)
        servers = gate.mcpRoutes(config, (launcher :: apps).map(_ -> Routes.empty))
        now <- core.now
        root = config.publicUrl("")
        rootRoutes = gate.protect(launcher, root, servers(launcher.name))
        consent = Set("sayings_add_saying", "help_record_check_in", "list_add_items")
        access = core.signer.sign(Purpose.Access, McpGrant(admin, "test", root + "/mcp", None, now + 60, Some(consent)))
        signed = (req: Request) => rootRoutes.runZIO(req.addHeader(Header.Authorization.Bearer(access))).flatMap(_.body.asString)
        approved <- signed(rpc("tools/list"))
        trip <- signed(rpc("tools/call", """{"name":"cbbus_next_bus","arguments":{"from":"Rec Center","to":"CBMR"}}"""))
        invalid <- signed(rpc("tools/call", """{"name":"sayings_add_saying","arguments":{"text":"Test","authorName":"Forged"}}"""))
        checks <- ZIO.foreach(launcher :: apps.filterNot(_.servesMcp)) { app =>
          val base = config.publicUrl(app.subdomain)
          val token = core.signer.sign(Purpose.Access, McpGrant(admin, "test", base + "/mcp", None, now + 60))
          val routes = if app.access == Access.Public then servers(app.name) else gate.protect(app, base, servers(app.name))
          def call(req: Request) =
            val request = if app.access == Access.Public then req else req.addHeader(Header.Authorization.Bearer(token))
            routes.runZIO(request).flatMap(_.body.asString)
          for
            body <- call(rpc("tools/list"))
            tools = body.fromJson[Json.Obj].toOption.flatMap(_.get("result")).flatMap(_.asObject)
              .flatMap(_.get("tools")).flatMap(_.asArray).toList.flatten.flatMap(_.asObject)
            names = tools.flatMap(_.get("name").flatMap(_.asString))
            reads = if app.name == Launcher.Name then
              apps.flatMap(a => a.agentReads.map(r => (s"${a.name}_${r.name}", r)))
            else app.agentReads.map(r => r.name -> r)
            data <- ZIO.foreach(reads.collect { case (name, r) if r.source.isInstanceOf[AppRead.Source.Data] => name }) { name =>
              call(rpc("tools/call", s"""{"name":"$name","arguments":{}}""")).map { response =>
                assertTrue(response.contains("content"), !response.contains("\"isError\":true"), !response.contains("unavailable"))
              }
            }
            extra = if app.name == Launcher.Name then
              apps.flatMap(a => a.agentTools.filterNot(_.writes).map(op => s"${a.name}_${op.name}"))
            else app.agentTools.filterNot(_.writes).map(_.name)
            expected = extra ++ reads.map(_._1) ++ (if app.name == Launcher.Name then List("list_apps", "read_app") ++ apps.flatMap(a => a.agentViews.flatMap(_.helpers.map(a.name + "_" + _))) else Nil)
            // Reads that may write with a shared permission (feasts_prepare_groceries add=true) say so.
            mayWrite = if app.name == Launcher.Name then
              apps.flatMap(a => a.agentTools.filter(_.permission.nonEmpty).map(op => s"${a.name}_${op.name}")).toSet
            else app.agentTools.filter(_.permission.nonEmpty).map(_.name).toSet
            documented = tools.forall { t =>
              t.get("description").flatMap(_.asString).exists(_.nonEmpty) &&
              t.get("annotations").flatMap(_.asObject).flatMap(_.get("readOnlyHint"))
                .contains(Json.Bool(!t.get("name").flatMap(_.asString).exists(mayWrite))) &&
              t.get("inputSchema").flatMap(_.asObject).flatMap(_.get("examples")).flatMap(_.asArray).exists(_.nonEmpty)
            }
          yield data.foldLeft(assertTrue(names.sorted == expected.sorted, names.nonEmpty, documented))(_ && _)
        }
      yield assertTrue(apps.forall(_.agentReads.nonEmpty), consent.forall(name => approved.contains(name)),
        approved.contains("\"readOnlyHint\":false"), trip.contains("planUrl"), invalid.contains("Unexpected argument")) && TestResult.all(checks*)
    },
    test("tools with views name them, and the root and the app's endpoint both serve them, loading only from the app") {
      val options = AuthConfig(Array.fill(32)(1.toByte), Set(admin), None, None, devLogin = true)
      def result(body: String) = body.fromJson[Json.Obj].toOption.flatMap(_.get("result")).flatMap(_.asObject)
      for
        grants <- GrantStore.inMemory()
        ids <- IdentityStore.inMemory()
        client <- Client.default.build.map(_.get[Client])
        core <- CentralAuth.make(config, options, grants, ids, client, apps :+ Launcher.registration)
        gate = AuthGate(core)
        launcher = Launcher(core, config, apps)
        servers = gate.mcpRoutes(config, (launcher :: apps).map(_ -> Routes.empty))
        now <- core.now
        root = config.publicUrl("")
        token = core.signer.sign(Purpose.Access, McpGrant(admin, "test", root + "/mcp", None, now + 60))
        rootCall = (req: Request) => gate.protect(launcher, root, servers(launcher.name)).runZIO(req.addHeader(Header.Authorization.Bearer(token))).flatMap(_.body.asString)
        schedule <- rootCall(rpc("resources/read", """{"uri":"ui://openspaces/schedule"}"""))
        rootList <- rootCall(rpc("tools/list"))
        directory <- rootCall(rpc("tools/call", """{"name":"list_apps","arguments":{}}"""))
        withViews = apps.filter(_.agentViews.nonEmpty).filterNot(_.servesMcp)
        checks <- ZIO.foreach(withViews.flatMap(app => app.agentTools.filter(_.view.nonEmpty).map(app -> _))) { (app, op) =>
          val base = config.publicUrl(app.subdomain)
          val uri = s"ui://${app.name}/${op.view.get}"
          val direct = (req: Request) =>
            (if app.access == Access.Public then servers(app.name) else gate.protect(app, base, servers(app.name)))
              .runZIO(req.addHeader(Header.Authorization.Bearer(core.signer.sign(Purpose.Access, McpGrant(admin, "test", base + "/mcp", None, now + 60)))))
              .flatMap(_.body.asString)
          for
            rootTools <- rootCall(rpc("tools/list"))
            directTools <- direct(rpc("tools/list"))
            rootPage <- rootCall(rpc("resources/read", s"""{"uri":"$uri"}"""))
            directPage <- direct(rpc("resources/read", s"""{"uri":"$uri"}"""))
            listed <- rootCall(rpc("resources/list"))
            init <- rootCall(rpc("initialize", """{"protocolVersion":"2025-11-25","capabilities":{},"clientInfo":{"name":"t","version":"0"}}"""))
            call <- rootCall(rpc("tools/call", s"""{"name":"${app.name}_${op.name}","arguments":{"from":"Rec Center","to":"CBMR"}}"""))
            names = (body: String, name: String) => result(body).flatMap(_.get("tools")).flatMap(_.asArray).toList.flatten
              .flatMap(_.asObject).find(_.get("name").contains(Json.Str(name)))
              .flatMap(_.get("_meta")).flatMap(_.asObject).flatMap(_.get("ui")).flatMap(_.asObject).flatMap(_.get("resourceUri"))
            page = result(rootPage).flatMap(_.get("contents")).flatMap(_.asArray).flatMap(_.headOption).flatMap(_.asObject)
          yield assertTrue(
            names(rootTools, s"${app.name}_${op.name}").contains(Json.Str(uri)),
            names(directTools, op.name).contains(Json.Str(uri)),
            page.flatMap(_.get("mimeType")).contains(Json.Str("text/html;profile=mcp-app")),
            page.flatMap(_.get("text")).flatMap(_.asString).exists(_.contains(s"""<base href="$base/">""")),
            rootPage.contains(s""""resourceDomains":["$base"]"""), directPage == rootPage, listed.contains(uri),
            init.contains("io.modelcontextprotocol/ui"),
            result(call).flatMap(_.get("structuredContent")).flatMap(_.asObject).exists(_.get("plan").nonEmpty),
          )
        }
      yield assertTrue(withViews.nonEmpty, result(schedule).flatMap(_.get("contents")).flatMap(_.asArray).flatMap(_.headOption)
        .flatMap(_.asObject).flatMap(_.get("text")).flatMap(_.asString).exists(_.contains("data-prefix=\"openspaces_\"")), schedule.contains("ws://openspaces.localhost:8080"),
        rootList.contains("ui://openspaces/schedule"), rootList.contains("openspaces_live_ticket"),
        !directory.contains("openspaces_live_ticket"), !directory.contains("openspaces_schedule_state")) && TestResult.all(checks*)
    },
  )
