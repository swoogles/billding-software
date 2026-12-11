package co.wtf.openspaces.auth

import co.wtf.openspaces.Person
import zio.*

/** What central sign-in says about OpenSpaces access, and the people known to be approved.
  *
  * A central grant (auth.<domain>/admin) is the one switch for the people who hold it: it approves
  * them here, and OpenSpaces' own Revoke leaves them alone. Everyone else is approved or revoked in
  * OpenSpaces' admin view.
  *
  * `approved` saves a database lookup on every request. Revoking takes the person out of it, so
  * their next request finds them waiting again (and asks for access centrally).
  */
final case class CentralGrants(hasGrant: String => UIO[Boolean], approved: Ref[Set[Person]]):
  def forget(username: String): UIO[Unit] = approved.update(_ - Person(username))

object CentralGrants:
  def layer(hasGrant: String => UIO[Boolean]): ULayer[CentralGrants] =
    ZLayer.fromZIO(Ref.make(Set.empty[Person]).map(CentralGrants(hasGrant, _)))
