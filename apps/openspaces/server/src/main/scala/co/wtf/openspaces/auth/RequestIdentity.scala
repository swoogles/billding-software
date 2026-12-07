package co.wtf.openspaces.auth

import co.wtf.openspaces.Person
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*

/** Who is making the current request, as central sign-in verified it.
  *
  * OpenSpaces prefers GitHub: someone who has ever signed in with GitHub (linked by verified
  * email) is their GitHub login, whichever way they signed in this time. Anyone else is their
  * email address. An email can never be mistaken for a GitHub login (GitHub logins have no '@'),
  * so nobody signing in with Google can take over a GitHub user's name.
  */
object RequestIdentity:

  /** The verified person for the request being handled. */
  val current: FiberRef[Option[Person]] =
    Unsafe.unsafe(implicit unsafe => FiberRef.unsafe.make(Option.empty[Person]))

  def personOf(request: Request): Option[Person] =
    SignedInUser.githubLogin(request).orElse(SignedInUser.email(request)).map(Person(_))

  /** The cookie the web client reads its own name from. Display only: the server never trusts
    * it, only the gate's headers.
    */
  val NameCookie = "github_username"

  /** Sets [[current]] (and AdminGuard's caller) for every request, and keeps the client's name
    * cookie in step with the verified identity.
    */
  def middleware(routes: Routes[Any, Response]): Routes[Any, Response] =
    routes.transform { handler =>
      Handler.fromFunctionZIO[Request] { request =>
        val person = personOf(request)
        ZIO.scoped(
          current.locally(person)(AdminGuard.caller.locally(person.map(Person.unwrap))(handler(request)))
        ).map { response =>
          person match
            case Some(p) if request.cookie(NameCookie).map(_.content).forall(_ != Person.unwrap(p)) =>
              response.addCookie(Cookie.Response(NameCookie, Person.unwrap(p), path = Some(Path.root), isHttpOnly = false,
                sameSite = Some(Cookie.SameSite.Lax)))
            case _ => response
        }
      }
    }
