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
/** What central sign-in says the person may do here: `granted` (a central grant for OpenSpaces, or
  * an admin) lets them take part; `admin` (a site admin) lets them run the event too.
  */
final case class Access(granted: Boolean, admin: Boolean)

object Access:
  val none: Access = Access(granted = false, admin = false)

  def of(request: Request): Access =
    val admin = SignedInUser.isAdmin(request)
    Access(granted = admin || SignedInUser.isGranted(request), admin = admin)

object RequestIdentity:

  /** The verified person for the request being handled. */
  val current: FiberRef[Option[Person]] =
    Unsafe.unsafe(implicit unsafe => FiberRef.unsafe.make(Option.empty[Person]))

  /** What they may do, for the request being handled. */
  val access: FiberRef[Access] =
    Unsafe.unsafe(implicit unsafe => FiberRef.unsafe.make(Access.none))

  def personOf(request: Request): Option[Person] =
    SignedInUser.githubLogin(request).orElse(SignedInUser.email(request)).map(Person(_))

  /** The cookie the web client reads its own name from. Display only: the server never trusts
    * it, only the gate's headers.
    */
  val NameCookie = "github_username"

  /** Sets [[current]] and [[access]] (and AdminGuard's caller) for every request, and keeps the
  * client's name cookie in step with the verified identity. Someone signed in without a grant
  * asks for access on every response (see SignedInUser.askForAccess), which lists them on the
  * central admin page (auth.<domain>/admin), where an admin lets them in.
  */
  def middleware(
    routes: Routes[Any, Response],
    /** The name central sign-in has for them (`SignedInUser.name`), on every request that has one. */
    onName: (Person, String) => UIO[Unit] = (_, _) => ZIO.unit,
  ): Routes[Any, Response] =
    routes.transform { handler =>
      Handler.fromFunctionZIO[Request] { request =>
        val person = personOf(request)
        val may    = Access.of(request)
        ZIO.foreachDiscard(person.zip(SignedInUser.name(request)))(onName.tupled) *> ZIO.scoped(
          current.locally(person)(access.locally(may)(AdminGuard.caller.locally(person.map(Person.unwrap))(handler(request))))
        ).map { response =>
          val asked = if person.isDefined && !may.granted then SignedInUser.askForAccess(response) else response
          person match
            case Some(p) if request.cookie(NameCookie).map(_.content).forall(_ != Person.unwrap(p)) =>
              asked.addCookie(Cookie.Response(NameCookie, Person.unwrap(p), path = Some(Path.root), isHttpOnly = false,
                sameSite = Some(Cookie.SameSite.Lax)))
            case _ => asked
        }
      }
    }
