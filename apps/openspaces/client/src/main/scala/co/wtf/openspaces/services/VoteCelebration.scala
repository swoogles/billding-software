package co.wtf.openspaces.services

import com.billding.platform.client.Burst
import org.scalajs.dom

import co.wtf.openspaces.{AppState, TopicId}
import co.wtf.openspaces.discussions.VotePosition

/** My own vote landed: its card bursts (TopicCard draws it) and pops, grey for not interested. */
object VoteCelebration:
  def apply(topicId: TopicId, position: VotePosition): Unit =
    AppState.celebratingTopics.update(_ + (topicId -> position))
    Burst.pop(position match
      case VotePosition.Interested    => Burst.Warm
      case VotePosition.NotInterested => Burst.Grey
    )
    dom.window.setTimeout(() => AppState.celebratingTopics.update(_ - topicId), Burst.Ms): Unit
