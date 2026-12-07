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

  def email(request: Request): Option[String] = request.headers.get(HeaderName)

  /** The person's GitHub login, when they have ever signed in with GitHub (linked by verified
    * email), whichever way they signed in this time.
    */
  def githubLogin(request: Request): Option[String] = request.headers.get(GitHubLoginHeader)

  /** The request with every identity header removed. */
  def stripClaims(request: Request): Request =
    request.removeHeader(HeaderName).removeHeader(GitHubLoginHeader)

  /** What the gate adds to a request it lets through. */
  def claim(request: Request, email: String, githubLogin: Option[String]): Request =
    githubLogin.foldLeft(stripClaims(request).addHeader(HeaderName, email))((r, login) => r.addHeader(GitHubLoginHeader, login))
