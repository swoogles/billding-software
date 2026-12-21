package com.billding.list

import com.billding.platform.db.{UserDocs, database}
import com.billding.platform.hosting.{Access, AppContext, AppRead, HostedApp}
import com.billding.platform.pwa.WebApp
import zio.*
import zio.http.*

import javax.sql.DataSource

/** List, at list.family.<domain>: the family's shopping lists, Groceries from Feasts and everything
  * else by hand.
  */
object ListApp extends HostedApp:
  val name      = "list"
  val subdomain = "list.family"
  override val title       = "List"
  override val description = "The family's shopping lists: Groceries from Feasts, everything else by hand"
  // The family only, like Feasts.
  val access    = Access.Members(Set("family"))

  // The host publishes these reads on this app and the root MCP endpoint.
  override val agentReads = List(
    AppRead.field("my_notes", "List my saved notes in this app.", "/api/me", "items"),
  )

  val web = WebApp(
    folder          = "list",
    name            = "List",
    shortName       = "List",
    description     = "The family's shopping lists: Groceries from Feasts, everything else by hand",
    themeColor      = "#2f8f5b",
    backgroundColor = "#2f8f5b",
  )

  val Schema = "list"

  def routes(context: AppContext): ZIO[Scope, Throwable, Routes[Any, Response]] =
    context.database(Schema).flatMap(build)

  /** The page and each person's notes. */
  def build(pool: DataSource): Task[Routes[Any, Response]] =
    UserDocs.open(pool).map(docs =>
      Routes(Method.GET / "" -> handler(web.page))
        ++ UserDocs.routes(docs, Notes(), stage = name)(Notes.check)
        ++ web.routes
    )
