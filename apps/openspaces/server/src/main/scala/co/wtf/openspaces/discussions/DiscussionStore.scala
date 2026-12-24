package co.wtf.openspaces.discussions

import zio.*
import co.wtf.openspaces.discussions.{DiscussionAction, DiscussionActionConfirmed}
import co.wtf.openspaces.discussions.DiscussionState

/** Common interface for discussion storage (in-memory or persistent) */
trait DiscussionStore:
  def snapshot: UIO[DiscussionState]
  def applyAction(discussionAction: DiscussionAction): Task[DiscussionActionConfirmed]
  def applyConfirmed(action: DiscussionActionConfirmed): UIO[Unit]
  def reloadFromDatabase: Task[DiscussionState]
  /** What it is now, if the Blood version or anyone else has changed it since this last said. */
  def catchUp(versions: Map[co.wtf.openspaces.db.Board.Part, Long]): Task[Option[DiscussionState]]
