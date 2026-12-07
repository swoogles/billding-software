package co.wtf.openspaces.auth

import zio.*
import zio.http.*
import zio.json.*

/** Who is really calling, for routes that must not trust a username the caller supplies.
  *
  * - Every `/api/admin/...` request must come from someone central sign-in verified (see
  *   [[RequestIdentity]]) whose OpenSpaces name is in `ADMIN_USERS`: 401 without one, 403 for
  *   anyone else. Query parameters such as `adminUsername`, and any Authorization header, decide
  *   nothing.
  * - `/api/auth/status` is open, but learns the verified login through [[caller]], so only an
  *   admin sees the user lists.
  */
object AdminGuard:

  /** The verified OpenSpaces name of the current request, set by [[RequestIdentity.middleware]]. */
  val caller: FiberRef[Option[String]] =
    Unsafe.unsafe(implicit unsafe => FiberRef.unsafe.make(Option.empty[String]))

  private def isAdminPath(path: String) = path == "/api/admin" || path.startsWith("/api/admin/")
  private def identifies(path: String) = isAdminPath(path) || path == "/api/auth/status"

  private def refuse(status: Status, message: String): Response =
    Response.json(Map("success" -> false.toString, "message" -> message).toJson).status(status)

  def apply[R](routes: Routes[R, Response]): Routes[R & AdminConfig, Response] =
    routes.transform: handler =>
      Handler.fromFunctionZIO[Request]: request =>
        val path = request.path.encode
        if !identifies(path) then ZIO.scoped(handler(request))
        else
          for
            who      <- caller.get
            admin    <- ZIO.serviceWith[AdminConfig](config => who.exists(config.isAdmin))
            response <-
              if isAdminPath(path) && who.isEmpty then
                ZIO.succeed(refuse(Status.Unauthorized, "Sign in as an admin."))
              else if isAdminPath(path) && !admin then
                ZIO.succeed(refuse(Status.Forbidden, s"${who.get} isn't an admin."))
              else ZIO.scoped(handler(request))
          yield response
