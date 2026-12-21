package co.wtf.openspaces.auth

import co.wtf.openspaces.db.{UserRepository, UserRow}
import zio.*

/** The names OpenSpaces shows for people. Central sign-in knows each person's GitHub profile name
  * and passes it on every request (`SignedInUser.name`); [[RequestIdentity.middleware]] hands it
  * to [[noteName]], which keeps it in the users table. Someone known only by a login (a test
  * user, or a GitHub account with no name set) shows as that login.
  */
trait Profiles:
  /** The person's row, created now if they're new. */
  def ensureUser(username: String): Task[UserRow]

  /** Keeps the name sign-in reported for `username`; a write only when it changed. */
  def noteName(username: String, name: String): UIO[Unit]

final class ProfilesLive(users: UserRepository, noted: Ref[Map[String, String]]) extends Profiles:
  def ensureUser(username: String): Task[UserRow] =
    for
      existing <- users.findByUsername(username)
      row      <- existing match
                    case Some(row) if row.displayName.exists(_.trim.nonEmpty) => ZIO.succeed(row)
                    case _ => users.upsert(username, Some(username)).map(_.user)
    yield row

  def noteName(username: String, name: String): UIO[Unit] =
    val trimmed = name.trim
    noted.get.flatMap { known =>
      ZIO.unless(trimmed.isEmpty || known.get(username).contains(trimmed))(
        users.upsert(username, Some(trimmed)) *> noted.update(_.updated(username, trimmed))
      ).unit
    }.catchAllCause(cause =>
      ZIO.logWarningCause(s"Couldn't keep the display name for $username", cause)
        @@ ZIOAspect.annotated("stage", "openspaces-profile-name")
    )

object Profiles:
  val layer: ZLayer[UserRepository, Nothing, Profiles] =
    ZLayer.fromZIO(
      for
        users <- ZIO.service[UserRepository]
        noted <- Ref.make(Map.empty[String, String])
      yield ProfilesLive(users, noted)
    )
