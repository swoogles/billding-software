package com.billding.dance

import com.billding.platform.hosting.Requests.*
import com.billding.platform.hosting.{Refused, SignedInUser}
import zio.*
import zio.http.*

/** What the leaders post for everyone (videos, to-dos): admins and grant holders, who are granted
  * Move the Butte on the admin page.
  */
object Leaders:
  def canEdit(r: Request): Boolean = SignedInUser.isGranted(r) || SignedInUser.isAdmin(r)

  /** Signed in and a leader: runs `f` with their email; otherwise a 401 or 403. */
  def only(stage: String, r: Request, what: String)(f: String => Task[Response]): UIO[Response] =
    as(stage, r, s"Sign in to change $what.") { me =>
      if canEdit(r) then f(me) else refuse(Status.Forbidden, s"Only the leaders and admins can change $what.")
    }

  /** The answer to a change that names something no longer there. */
  def gone(what: String)(found: Boolean): IO[Refused, Response] =
    if found then ZIO.succeed(Response.status(Status.NoContent)) else refuse(Status.NotFound, s"That $what is gone.")
