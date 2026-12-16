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
        consent = Set("sayings_add_saying", "help_record_check_in")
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
            expected = extra ++ reads.map(_._1) ++ (if app.name == Launcher.Name then List("list_apps", "read_app") else Nil)
            documented = tools.forall { t =>
              t.get("description").flatMap(_.asString).exists(_.nonEmpty) &&
              t.get("annotations").flatMap(_.asObject).flatMap(_.get("readOnlyHint")).contains(Json.Bool(true)) &&
              t.get("inputSchema").flatMap(_.asObject).flatMap(_.get("examples")).flatMap(_.asArray).exists(_.nonEmpty)
            }
          yield data.foldLeft(assertTrue(names.sorted == expected.sorted, names.nonEmpty, documented))(_ && _)
        }
      yield assertTrue(apps.forall(_.agentReads.nonEmpty), consent.forall(name => approved.contains(name)),
        approved.contains("\"readOnlyHint\":false"), trip.contains("planUrl"), invalid.contains("Unexpected argument")) && TestResult.all(checks*)
    },
  )
