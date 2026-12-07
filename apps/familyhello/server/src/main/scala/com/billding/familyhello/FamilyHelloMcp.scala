package com.billding.familyhello

import com.billding.platform.hosting.SignedInUser
import com.jamesward.ziohttp.mcp.*
import zio.*
import zio.http.*
import zio.schema.*

/** The family app's MCP server at /mcp. It has no auth of its own: the gate in front of it only
  * lets through calls with a token issued for this app, from someone with a grant for it, and
  * says who they are with [[SignedInUser]].
  */
object FamilyHelloMcp:

  /** Who is calling, for the request being handled. */
  private val caller: FiberRef[Option[String]] =
    Unsafe.unsafe(implicit unsafe => FiberRef.unsafe.make(Option.empty[String]))

  final case class WhoAmI(email: String) derives Schema

  val whoami =
    McpTool("whoami")
      .description("The email address of the family member this assistant is acting for.")
      .annotations(readOnly = OptBool.True, destructive = OptBool.False, openWorld = OptBool.False)
      .handle[Any, ToolError, WhoAmI]:
        caller.get.someOrFail(ToolError("No signed-in family member for this request.")).map(WhoAmI(_))

  private val server =
    McpServer("familyhello", "1.0.0")
      .instructions("A placeholder family app. Use whoami to see which family member you're acting for.")
      .tool(whoami)

  val routes: Routes[Any, Response] =
    server.statelessRoutes.transform(handler =>
      Handler.fromFunctionZIO[Request](request => ZIO.scoped(caller.locally(SignedInUser.email(request))(handler(request))))
    )
