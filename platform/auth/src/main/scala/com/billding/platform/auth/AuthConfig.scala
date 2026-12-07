package com.billding.platform.auth

import java.util.Base64

/** The auth server's settings. Its provider credentials are its own (AUTH_ prefixed), separate
  * from any app's, because each provider calls back to auth.<domain>, not to an app.
  */
final case class AuthConfig(
  signingKey: Array[Byte],
  /** Emails that may use every app and manage grants, whatever the grants table says. */
  admins: Set[String],
  google: Option[OAuthClient],
  github: Option[OAuthClient],
  /** Lets anyone type an email and be signed in as it. Only ever on a localhost host. */
  devLogin: Boolean,
  /** Email sign-in links are sent through this account. Without it, email sign-in is off
    * (except locally with dev login, where the links go to the log).
    */
  smtp: Option[SmtpSettings] = None,
):
  override def toString =
    s"AuthConfig(signingKey=<${signingKey.length} bytes>, admins=$admins, google=${google.isDefined}, github=${github.isDefined}, devLogin=$devLogin, smtp=$smtp)"

final case class OAuthClient(clientId: String, clientSecret: String):
  override def toString = s"OAuthClient($clientId, <secret ${clientSecret.length} chars>)"

object AuthConfig:
  /** Reads:
    *   - AUTH_SIGNING_KEY (required): at least 32 random bytes, base64. `openssl rand -base64 32`.
    *   - AUTH_ADMIN_EMAILS: comma-separated.
    *   - AUTH_GOOGLE_CLIENT_ID and AUTH_GOOGLE_CLIENT_SECRET: Google sign-in, when both are set.
    *   - AUTH_GITHUB_CLIENT_ID and AUTH_GITHUB_CLIENT_SECRET: GitHub sign-in, when both are set.
    *   - AUTH_DEV_LOGIN=true: sign in by typing an email. Refused unless the host is local.
    *   - AUTH_SMTP_USER and AUTH_SMTP_PASSWORD: email sign-in links, when both are set. Optional
    *     with them: AUTH_SMTP_HOST (smtp.gmail.com), AUTH_SMTP_PORT (465), AUTH_EMAIL_FROM (the
    *     user, or an alias it may send as) and AUTH_EMAIL_FROM_NAME.
    *
    * Returns every problem at once, each naming its variable, never its value.
    */
  def fromEnv(env: Map[String, String], hostIsLocal: Boolean): Either[List[String], AuthConfig] =
    def value(name: String) = env.get(name).map(_.trim).filter(_.nonEmpty)

    val key: Either[String, Array[Byte]] =
      value("AUTH_SIGNING_KEY") match
        case None => Left("AUTH_SIGNING_KEY is not set (make one with: openssl rand -base64 32)")
        case Some(raw) =>
          scala.util.Try(Base64.getDecoder.decode(raw)).toOption match
            case None                         => Left(s"AUTH_SIGNING_KEY is not base64 (length ${raw.length})")
            case Some(bytes) if bytes.length < 32 => Left(s"AUTH_SIGNING_KEY decodes to ${bytes.length} bytes; it needs at least 32")
            case Some(bytes)                  => Right(bytes)

    def client(provider: String): Either[String, Option[OAuthClient]] =
      (value(s"AUTH_${provider}_CLIENT_ID"), value(s"AUTH_${provider}_CLIENT_SECRET")) match
        case (Some(id), Some(secret)) => Right(Some(OAuthClient(id, secret)))
        case (None, None)             => Right(None)
        case (Some(_), None)          => Left(s"AUTH_${provider}_CLIENT_ID is set but AUTH_${provider}_CLIENT_SECRET is not")
        case (None, Some(_))          => Left(s"AUTH_${provider}_CLIENT_SECRET is set but AUTH_${provider}_CLIENT_ID is not")

    val devLogin: Either[String, Boolean] =
      value("AUTH_DEV_LOGIN").map(_.toLowerCase) match
        case None | Some("false")          => Right(false)
        case Some("true") if hostIsLocal   => Right(true)
        case Some("true")                  => Left("AUTH_DEV_LOGIN=true is only allowed when BASE_DOMAIN is localhost")
        case Some(other)                   => Left(s"AUTH_DEV_LOGIN must be true or false (got ${other.length} chars)")

    val smtp: Either[String, Option[SmtpSettings]] =
      (value("AUTH_SMTP_USER"), value("AUTH_SMTP_PASSWORD")) match
        case (None, None)       => Right(None)
        case (Some(_), None)    => Left("AUTH_SMTP_USER is set but AUTH_SMTP_PASSWORD is not")
        case (None, Some(_))    => Left("AUTH_SMTP_PASSWORD is set but AUTH_SMTP_USER is not")
        case (Some(user), Some(password)) =>
          value("AUTH_SMTP_PORT").fold(Right(465))(raw => raw.toIntOption.filter(p => p > 0 && p < 65536).toRight(
            s"AUTH_SMTP_PORT must be a port number (got ${raw.length} chars)"
          )).map(port =>
            Some(SmtpSettings(
              host = value("AUTH_SMTP_HOST").getOrElse("smtp.gmail.com"),
              port = port,
              user = user,
              // Google shows app passwords in groups of four ("abcd efgh ..."); the spaces aren't part of it.
              password = password.replace(" ", ""),
              from = value("AUTH_EMAIL_FROM").getOrElse(user),
              fromName = value("AUTH_EMAIL_FROM_NAME").getOrElse("Billding Software"),
            ))
          )

    val admins = value("AUTH_ADMIN_EMAILS").toList.flatMap(_.split(',')).map(Grant.normalizeEmail).filter(_.nonEmpty).toSet
    val google = client("GOOGLE")
    val github = client("GITHUB")

    val problems = List(key, google, github, devLogin, smtp).collect { case Left(problem) => problem }
    val noWayIn =
      Option.when(google.contains(None) && github.contains(None) && smtp.contains(None) && devLogin.contains(false))(
        "no sign-in method: set AUTH_GOOGLE_CLIENT_ID/SECRET, AUTH_GITHUB_CLIENT_ID/SECRET, AUTH_SMTP_USER/PASSWORD, or locally AUTH_DEV_LOGIN=true"
      )
    (problems ++ noWayIn) match
      case Nil      => Right(AuthConfig(key.toOption.get, admins, google.toOption.flatten, github.toOption.flatten, devLogin.toOption.get,
                        smtp.toOption.flatten))
      case problems => Left(problems)
