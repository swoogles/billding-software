package com.billding.platform.hosting

import com.billding.platform.text.Html

/** An MCP Apps view (SEP-1865): an HTML page an AI host renders for a tool's result instead of
  * letting the model reformat it. A tool names its view with `AppTool.view`.
  *
  * The host serves it at `ui://<app>/<name>` from the app's own MCP endpoint and from the root, so
  * either connection shows the same view. Views default to the app's public URL, which `html`
  * receives (no trailing `/`). Make the page a shell with no account data: whoever has the URI can
  * read it, and the tool result supplies the data.
  */
final case class AppView(name: String, description: String, html: String => String,
    nativeReads: Set[String] = Set.empty, helpers: List[String] = Nil,
    extraResources: List[String] = Nil, liveSocket: Boolean = false):
  require(name.matches("[a-z0-9-]{1,40}"), s"View name must be lowercase letters, digits and dashes: $name")

object AppView:
  /** A view's page: the app's stylesheets, a few rules of the view's own (`css`), and its
    * `/agentview.js` (the app's `agentview/`, which talks to the AI app through platform/client's
    * `AgentHost`). Everything is by absolute URL: a host may block `<base>`, which would leave the
    * view blank (Claude on Android did). `data` reaches the script as `AgentHost.data(name)`; the
    * app's URL always does. `theme` is "light" for an app without a dark look, as its own page says.
    * A stylesheet must be one of the app's `publicPaths`: the view has no sign-in cookie.
    */
  def page(base: String, title: String, stylesheets: List[String], css: String = "", data: Map[String, String] = Map.empty, theme: String = ""): String =
    val links  = stylesheets.map(s => s"""<link rel="stylesheet" href="$base$s">""").mkString("\n")
    val values = (data + ("app-url" -> base)).map((k, v) => s"""data-$k="${Html.escape(v)}"""").mkString(" ")
    val look   = if theme.isEmpty then "" else s""" data-theme="$theme""""
    s"""<!doctype html>
       |<html lang="en"$look>
       |<head>
       |<meta charset="utf-8">
       |<meta name="viewport" content="width=device-width, initial-scale=1">
       |<base href="$base/">
       |<title>${Html.escape(title)}</title>
       |$links
       |<style>
       |  .AgentView-notice { padding: 8px 12px; border-radius: 8px; background: rgba(127, 127, 127, 0.15); }
       |$css
       |</style>
       |</head>
       |<body>
       |<div id="app" $values></div>
       |<script src="$base/agentview.js"></script>
       |</body>
       |</html>
       |""".stripMargin
