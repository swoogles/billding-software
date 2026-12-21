package co.wtf.openspaces

import co.wtf.openspaces.auth.RequestIdentity
import com.billding.platform.hosting.SignedInUser
import zio.http.*

/** Plays central sign-in for tests, in front of [[RequestIdentity.middleware]] as the real gate
  * is in front of the app:
  *
  *   - `Authorization: Bearer test_token_<login>` (API and WebSocket tests), or
  *   - a `test_user=<login>` cookie (browser tests)
  *
  * signs the request in as GitHub user `<login>`, with email `<login>@test.example`, granted
  * OpenSpaces unless the login starts with "pending", and a site admin if it's one of [[Admins]].
  * Anything else is a request from nobody. Identity headers a test sends itself are dropped, as the host drops
  * them.
  */
object TestGate:
  val TokenPrefix = "test_token_"
  val UserCookie  = "test_user"
  val Admins      = Set("boss", "preview", "admin")

  def accessOf(login: String): co.wtf.openspaces.auth.Access =
    val admin = Admins.contains(login)
    co.wtf.openspaces.auth.Access(granted = admin || !login.toLowerCase.startsWith("pending"), admin = admin)

  def loginOf(request: Request): Option[String] =
    request.headers.get("Authorization").map(_.trim)
      .collect { case h if h.regionMatches(true, 0, "Bearer ", 0, 7) => h.drop(7).trim }
      .filter(_.startsWith(TokenPrefix)).map(_.stripPrefix(TokenPrefix))
      .orElse(request.cookie(UserCookie).map(_.content))
      .filter(_.nonEmpty)

  def claim(request: Request): Request =
    loginOf(request) match
      case Some(login) =>
        val access = accessOf(login)
        SignedInUser.claim(request, s"$login@test.example", Some(login), granted = access.granted, admin = access.admin)
      case None        => SignedInUser.stripClaims(request)

  def apply(routes: Routes[Any, Response]): Routes[Any, Response] =
    RequestIdentity.middleware(routes).transform(handler => handler.contramap[Request](claim))
