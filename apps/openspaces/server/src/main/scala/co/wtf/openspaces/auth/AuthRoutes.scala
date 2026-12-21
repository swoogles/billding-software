package co.wtf.openspaces.auth

import co.wtf.openspaces.*
import co.wtf.openspaces.discussions.DiscussionActionConfirmed
import co.wtf.openspaces.db.UserRepository
import zio.*
import zio.http.*
import zio.json.EncoderOps

/** Who the person is here and what central sign-in lets them do (`/api/auth/status`), and the
  * admin's topic tools. Approving people is central sign-in's job (auth.<domain>/admin).
  */
case class AuthRoutes(
  userRepository: UserRepository,
  sessionService: SessionService,
):
  import neotype.unwrap
  import RandomActionApi._

  val routes: Routes[Any, Response] =
    Routes(
      authStatusGet.implement { case (username, _) =>
        for
          userOpt <- userRepository.findByUsername(username).orDie
          // Only the verified caller counts: a username in the query proves nothing.
          verified <- AdminGuard.caller.get
          access   <- RequestIdentity.access.get
          itsMe     = verified.contains(username)
          people   <- userRepository.findAll.orDie
        yield AuthStatusResponse(
          username = username,
          approved = itsMe && access.granted,
          isAdmin = itsMe && access.admin,
          slackLinked = userOpt.exists(u => u.slackUserId.isDefined && u.slackAccessToken.isDefined),
          people = people.toList.map(u => KnownPerson(u.githubUsername, u.displayName)),
        )
      },

      Method.GET / "api" / "admin" / "topics" ->
        handler { (req: Request) =>
          req.queryParam("adminUsername") match
            case None =>
              ZIO.succeed(
                Response
                  .json(UserActionResult(false, "Missing required query param: adminUsername").toJson)
                  .status(Status.BadRequest),
              )
            case Some(_) =>
              sessionService
                .listAllTopics
                .map(topics =>
                  Response
                    .json(AdminTopicsResponse(topics).toJson)
                    .status(Status.Ok),
                )
                .catchAll { err =>
                  ZIO.succeed(
                    Response
                      .json(UserActionResult(false, s"List topics failed with server error: ${err.getMessage}").toJson)
                      .status(Status.InternalServerError),
                  )
                }
        },

      Method.POST / "api" / "admin" / "topics" / "delete" ->
        handler { (req: Request) =>
          val adminUsernameOpt = req.queryParam("adminUsername")
          val topicIdOpt = req.queryParam("topicId").flatMap(value => scala.util.Try(value.toLong).toOption)

          (adminUsernameOpt, topicIdOpt) match
            case (None, _) =>
              ZIO.succeed(
                Response
                  .json(UserActionResult(false, "Missing required query param: adminUsername").toJson)
                  .status(Status.BadRequest),
              )
            case (_, None) =>
              ZIO.succeed(
                Response
                  .json(UserActionResult(false, "Missing or invalid required query param: topicId").toJson)
                  .status(Status.BadRequest),
              )
            case (Some(_), Some(topicId)) =>
              sessionService
                .deleteTopicAsAdmin(TopicId(topicId))
                .map { gone =>
                  if gone then
                    Response
                      .json(UserActionResult(true, s"Topic $topicId is now absent (deleted or already gone)").toJson)
                      .status(Status.Ok)
                  else
                    Response
                      .json(UserActionResult(false, s"Delete failed: topic $topicId still present after reconciliation").toJson)
                      .status(Status.InternalServerError)
                }
                .catchAll { err =>
                  ZIO.succeed(
                    Response
                      .json(UserActionResult(false, s"Delete failed with server error: ${err.getMessage}").toJson)
                      .status(Status.InternalServerError),
                  )
                }
        },
    )

object AuthRoutes:
  val layer: ZLayer[UserRepository & SessionService, Nothing, AuthRoutes] =
    ZLayer.fromFunction(AuthRoutes.apply _)
