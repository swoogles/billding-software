package com.billding.platform.hosting

import zio.http.*

/** Who is making a request to a members-only app, as the gate verified it.
  *
  * The host removes this header from every incoming request before routing, so only the gate
  * can set it: an app can trust it.
  */
object SignedInUser:
  val HeaderName       = "X-Billding-Email"
  val GitHubLoginHeader = "X-Billding-GitHub-Login"
  val GrantedHeader     = "X-Billding-Granted"
  val McpLocationHeader = "X-Billding-Mcp-Location"
  val McpWritesHeader = "X-Billding-Mcp-Writes"
  val AdminHeader       = "X-Billding-Admin"
  /** URL-encoded (UTF-8), since names aren't always ASCII; [[name]] decodes it. */
  val NameHeader        = "X-Billding-Name"
  /** Set by an app on a response to say this person is waiting for access it can't give itself
    * (OpenSpaces' pending screen). The gate records it for the admin page and strips it.
    */
  val AccessRequestHeader = "X-Billding-Access-Request"

  /** Marks a response: the signed-in person is asking for access to this app. */
  def askForAccess(response: Response): Response = response.addHeader(AccessRequestHeader, "1")

  def email(request: Request): Option[String] = request.headers.get(HeaderName)

  /** The person's GitHub login, when they have ever signed in with GitHub (linked by verified
    * email), whichever way they signed in this time.
    */
  def githubLogin(request: Request): Option[String] = request.headers.get(GitHubLoginHeader)

  /** The name the person goes by (their GitHub profile name), when an account they signed in
    * with gives one: for showing them, never for telling people apart.
    */
  def name(request: Request): Option[String] =
    request.headers.get(NameHeader).flatMap(v => scala.util.Try(java.net.URLDecoder.decode(v, "UTF-8")).toOption).filter(_.nonEmpty)

  /** Whether the person holds a grant for this app (or is an admin), as opposed to merely being
    * signed in. Lets an `Access.SignedIn` app keep some actions to the people it was granted to,
    * e.g. DistributedDiscussion lets anyone join by invite but only grant holders start a discussion.
    * Always true in a members-only app, since nobody else gets in.
    */
  def isGranted(request: Request): Boolean = request.headers.get(GrantedHeader).contains("true")

  /** Whether the person is a site admin (AUTH_ADMIN_EMAILS): for actions kept to the admins
    * alone, such as starting a Secret Santa exchange for now.
    */
  def isAdmin(request: Request): Boolean = request.headers.get(AdminHeader).contains("true")

  /** The request with every identity header removed. */
  def stripClaims(request: Request): Request =
    request.removeHeader(McpLocationHeader).removeHeader(McpWritesHeader).removeHeader(HeaderName).removeHeader(GitHubLoginHeader).removeHeader(GrantedHeader).removeHeader(AdminHeader).removeHeader(NameHeader)

  /** What the gate adds to a request it lets through. */
  def claim(request: Request, email: String, githubLogin: Option[String], granted: Boolean = false, admin: Boolean = false,
      name: Option[String] = None): Request =
    val claimed = stripClaims(request).addHeader(HeaderName, Emails.canonical(email))
    val withAdmin = if admin then claimed.addHeader(AdminHeader, "true") else claimed
    val withGrant = if granted then withAdmin.addHeader(GrantedHeader, "true") else withAdmin
    val withName = name.foldLeft(withGrant)((r, n) => r.addHeader(NameHeader, java.net.URLEncoder.encode(n, "UTF-8")))
    githubLogin.foldLeft(withName)((r, login) => r.addHeader(GitHubLoginHeader, login))
