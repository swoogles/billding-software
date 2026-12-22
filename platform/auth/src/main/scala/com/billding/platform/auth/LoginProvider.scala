package com.billding.platform.auth

import com.billding.platform.text.*
import zio.*
import zio.http.*
import zio.json.*

/** Who a provider says someone is. `email` is verified and lower-cased; `subject` is the
  * provider's stable id for the account; `login` is its username, where it has one (GitHub).
  */
/** `name`: what the account calls the person (GitHub's profile name), when it says. */
final case class VerifiedIdentity(email: String, provider: String, subject: String, login: Option[String], name: Option[String] = None)

/** A way to prove who you are. Each one ends in a verified email address. */
trait LoginProvider:
  /** Used in URLs: /login/<id>, /callback/<id>. */
  def id: String
  def label: String
  def authorizeUrl(state: String, redirectUri: String): String
  /** Trades the provider's code for who the person is, with a verified email. */
  def exchange(code: String, redirectUri: String): Task[VerifiedIdentity]

object LoginProvider:
  private def encode(s: String) = java.net.URLEncoder.encode(s, "UTF-8")

  /** A failed upstream call, logged with what an agent needs to diagnose it from the logs alone. */
  final case class UpstreamFailure(provider: String, stage: String, status: Int, reason: String)
      extends Exception(s"$provider $stage failed: HTTP $status, $reason")

  private def call(client: Client, provider: String, stage: String, request: Request): Task[String] =
    ZIO.scoped(client.request(request).flatMap(r => r.body.asString.map(r.status.code -> _)))
      .flatMap { (status, body) =>
        if status / 100 == 2 then ZIO.succeed(body)
        else
          // An error body from these endpoints holds an error code and description, never a secret.
          ZIO.fail(UpstreamFailure(provider, stage, status, body.take(300)))
      }
      .tapError(e =>
        ZIO.logWarning(s"$provider sign-in failed at $stage: ${e.getMessage}")
          @@ ZIOAspect.annotated("provider", provider) @@ ZIOAspect.annotated("stage", stage)
      )

  private def tokenForm(client: OAuthClient, code: String, redirectUri: String) =
    Body.fromURLEncodedForm(Form(
      FormField.simpleField("client_id", client.clientId),
      FormField.simpleField("client_secret", client.clientSecret),
      FormField.simpleField("code", code),
      FormField.simpleField("redirect_uri", redirectUri),
      FormField.simpleField("grant_type", "authorization_code"),
    ))

  private case class TokenResponse(access_token: Option[String], error: Option[String], error_description: Option[String])
      derives JsonDecoder

  private def accessToken(provider: String, json: String): Task[String] =
    ZIO.fromEither(json.fromJson[TokenResponse]).mapError(e => UpstreamFailure(provider, "token", 200, s"unreadable response: $e"))
      .flatMap(t =>
        ZIO.fromOption(t.access_token)
          .orElseFail(UpstreamFailure(provider, "token", 200, s"${t.error.getOrElse("no token")}: ${t.error_description.getOrElse("")}"))
      )

  /** Google, through its OpenID Connect endpoints. Only a verified email is accepted. */
  final class Google(oauth: OAuthClient, client: Client) extends LoginProvider:
    val id    = "google"
    val label = "Google"

    def authorizeUrl(state: String, redirectUri: String): String =
      "https://accounts.google.com/o/oauth2/v2/auth" +
        s"?client_id=${encode(oauth.clientId)}&redirect_uri=${encode(redirectUri)}&response_type=code" +
        s"&scope=${encode("openid email")}&state=${encode(state)}&prompt=select_account"

    private case class UserInfo(sub: String, email: Option[String], email_verified: Option[Boolean]) derives JsonDecoder

    def exchange(code: String, redirectUri: String): Task[VerifiedIdentity] =
      for
        tokenUrl <- ZIO.fromEither(URL.decode("https://oauth2.googleapis.com/token"))
        tokenRaw <- call(client, "google", "token", Request.post(tokenUrl, tokenForm(oauth, code, redirectUri)))
        token    <- accessToken("google", tokenRaw)
        infoUrl  <- ZIO.fromEither(URL.decode("https://openidconnect.googleapis.com/v1/userinfo"))
        infoRaw  <- call(client, "google", "userinfo", Request.get(infoUrl).addHeader(Header.Authorization.Bearer(token)))
        info     <- ZIO.fromEither(infoRaw.fromJson[UserInfo]).mapError(e => UpstreamFailure("google", "userinfo", 200, s"unreadable: $e"))
        email    <- ZIO.fromOption(info.email.filter(_ => info.email_verified.contains(true)))
                      .orElseFail(UpstreamFailure("google", "userinfo", 200, "no verified email on this Google account"))
      yield VerifiedIdentity(Grant.normalizeEmail(email), "google", info.sub, None)

  /** GitHub: the account's primary email, only when GitHub has verified it. */
  final class GitHub(oauth: OAuthClient, client: Client) extends LoginProvider:
    val id    = "github"
    val label = "GitHub"

    def authorizeUrl(state: String, redirectUri: String): String =
      "https://github.com/login/oauth/authorize" +
        s"?client_id=${encode(oauth.clientId)}&redirect_uri=${encode(redirectUri)}" +
        s"&scope=${encode("user:email")}&state=${encode(state)}"

    private case class Email(email: String, primary: Boolean, verified: Boolean) derives JsonDecoder
    private case class User(id: Long, login: String, name: Option[String]) derives JsonDecoder

    private def api(token: String, stage: String, path: String) =
      ZIO.fromEither(URL.decode(s"https://api.github.com$path")).flatMap(url =>
        call(client, "github", stage,
          Request.get(url)
            .addHeader(Header.Authorization.Bearer(token))
            .addHeader(Header.Accept(MediaType.application.json))
            .addHeader(Header.Custom("User-Agent", "billding-auth")))
      )

    def exchange(code: String, redirectUri: String): Task[VerifiedIdentity] =
      for
        tokenUrl  <- ZIO.fromEither(URL.decode("https://github.com/login/oauth/access_token"))
        tokenRaw  <- call(client, "github", "token",
                       Request.post(tokenUrl, tokenForm(oauth, code, redirectUri)).addHeader(Header.Accept(MediaType.application.json)))
        token     <- accessToken("github", tokenRaw)
        emailsRaw <- api(token, "emails", "/user/emails")
        emails    <- ZIO.fromEither(emailsRaw.fromJson[List[Email]]).mapError(e => UpstreamFailure("github", "emails", 200, s"unreadable: $e"))
        email     <- ZIO.fromOption(emails.find(e => e.primary && e.verified).map(_.email))
                       .orElseFail(UpstreamFailure("github", "emails", 200, "no verified primary email on this GitHub account"))
        userRaw   <- api(token, "user", "/user")
        user      <- ZIO.fromEither(userRaw.fromJson[User]).mapError(e => UpstreamFailure("github", "user", 200, s"unreadable: $e"))
      yield VerifiedIdentity(Grant.normalizeEmail(email), "github", user.id.toString, Some(user.login),
        user.name.flatMap(_.nonBlank))
