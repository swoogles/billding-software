package co.wtf.openspaces.auth

import zio.*

/** Who administers OpenSpaces: the people in ADMIN_USERS (conference organizers, by GitHub login
  * or email), and the site's central admins (AUTH_ADMIN_EMAILS), noted under the name OpenSpaces
  * knows them by as each one's requests arrive (see RequestIdentity).
  */
case class AdminConfig(
  adminUsers: Set[String],
  accessRequestChannelName: String,
  centralAdmins: java.util.Set[String] = java.util.concurrent.ConcurrentHashMap.newKeySet[String](),
):
  def isAdmin(username: String): Boolean =
    val name = com.billding.platform.hosting.Emails.canonical(username)
    adminUsers.contains(name) || centralAdmins.contains(name)

  /** The gate vouched that this person is a central admin. */
  def noteCentralAdmin(username: String): UIO[Unit] =
    ZIO.succeed(centralAdmins.add(com.billding.platform.hosting.Emails.canonical(username))).unit

object AdminConfig:
  private val DefaultAccessRequestChannelName = "access-requests"

  def fromEnv(env: Map[String, String]): UIO[AdminConfig] =
    ZIO.succeed:
      val adminUsersRaw = env.getOrElse("ADMIN_USERS", "swoogles")
      val adminUsers = adminUsersRaw
        .split(",")
        .map(com.billding.platform.hosting.Emails.canonical)
        .filter(_.nonEmpty)
        .toSet
      val accessRequestChannel = env.getOrElse(
        "SLACK_ACCESS_REQUEST_CHANNEL_NAME",
        env.getOrElse("SLACK_ACCESS_REQUEST_CHANNEL", DefaultAccessRequestChannelName),
      )
      AdminConfig(adminUsers, accessRequestChannel)

  def layer(env: Map[String, String]): ZLayer[Any, Nothing, AdminConfig] =
    ZLayer.fromZIO(fromEnv(env))
