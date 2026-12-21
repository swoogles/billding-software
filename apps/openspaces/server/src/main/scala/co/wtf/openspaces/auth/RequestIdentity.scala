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
    * cookie in step with the verified identity. `onGranted` runs first for someone the admin has
    * granted OpenSpaces centrally (auth.<domain>/admin), so the request already sees them approved.
    */
  def middleware(
    routes: Routes[Any, Response],
    onGranted: Person => UIO[Unit] = _ => ZIO.unit,
    /** Someone signed in but still waiting for approval: their responses ask for access (see
      * SignedInUser.askForAccess), which lists them on the central admin page.
      */
    isPending: Person => UIO[Boolean] = _ => ZIO.succeed(false),
    /** A central admin (the gate's admin claim): they administer OpenSpaces too. */
    onAdmin: Person => UIO[Unit] = _ => ZIO.unit,
    /** The name central sign-in has for them (`SignedInUser.name`), on every request that has one. */
    onName: (Person, String) => UIO[Unit] = (_, _) => ZIO.unit,
  ): Routes[Any, Response] =
    routes.transform { handler =>
      Handler.fromFunctionZIO[Request] { request =>
        val person = personOf(request)
        ZIO.foreachDiscard(person.zip(SignedInUser.name(request)))(onName.tupled) *>
        ZIO.foreachDiscard(person.filter(_ => SignedInUser.isAdmin(request)))(onAdmin) *>
        ZIO.foreachDiscard(person.filter(_ => SignedInUser.isGranted(request)))(onGranted) *> ZIO.scoped(
          current.locally(person)(AdminGuard.caller.locally(person.map(Person.unwrap))(handler(request)))
        ).flatMap { response =>
          val granted = SignedInUser.isGranted(request)
          ZIO.foldLeft(person.filterNot(_ => granted))(response)((r, p) => isPending(p).map(waiting => if waiting then SignedInUser.askForAccess(r) else r))
        }.map { response =>
          person match
            case Some(p) if request.cookie(NameCookie).map(_.content).forall(_ != Person.unwrap(p)) =>
              response.addCookie(Cookie.Response(NameCookie, Person.unwrap(p), path = Some(Path.root), isHttpOnly = false,
                sameSite = Some(Cookie.SameSite.Lax)))
            case _ => response
        }
      }
    }
