package com.billding.platform.hosting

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
