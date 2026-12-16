package com.billding.platform.auth

import zio.json.*

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

/** What a signed value is for. The purpose is part of what is signed, so a value signed for one
  * purpose (a sign-in code, say) never verifies as another (a session).
  */
enum Purpose(val label: String, val prefix: String):
  /** The auth server's own session: who is signed in, on auth.<domain> only. */
  case Central extends Purpose("central", "bsc_")
  /** A sign-in in progress on the auth server, carried through the provider as its `state`. */
  case Pending extends Purpose("pending", "bsp_")
  /** A one-time code the auth server hands an app, which the app trades for its session. */
  case Code extends Purpose("code", "bsac_")
  /** An app's session cookie: who is signed in to that one app. */
  case Session extends Purpose("session", "bss_")
  /** What an app sends to the auth server and expects back: where to return to. */
  case State extends Purpose("state", "bsst_")
  /** Proves a form on the auth server's admin page was rendered for this admin. */
  case Csrf extends Purpose("csrf", "bscs_")
  /** An MCP client registered through Dynamic Client Registration: its client_id. */
  case Client extends Purpose("client", "bscl_")
  /** An MCP authorization waiting on the consent page. */
  case McpRequest extends Purpose("mcp-request", "bsmr_")
  /** A one-time code for an MCP client. */
  case McpCode extends Purpose("mcp-code", "bsmc_")
  /** An MCP access token, bound to one app's /mcp. */
  case Access extends Purpose("access", "bsat_")
  /** An MCP refresh token, bound to the same app. */
  case Refresh extends Purpose("refresh", "bsrt_")
  /** A sign-in link sent by email. */
  case EmailLink extends Purpose("email-link", "bsel_")

/** Compact signed values: `<prefix><base64url(json)>.<base64url(HMAC-SHA256)>`.
  *
  * They let the auth server and apps hand out codes and sessions without storing them, so they
  * survive a restart. They are signed, not encrypted: nothing secret goes in them (an email, an
  * app name, expiry times).
  */
final class Signer(key: Array[Byte]):
  require(key.length >= 32, "the signing key needs at least 32 bytes")

  private val encoder = Base64.getUrlEncoder.withoutPadding
  private val decoder = Base64.getUrlDecoder

  private def mac(purpose: Purpose, payload: String): Array[Byte] =
    val hmac = Mac.getInstance("HmacSHA256")
    hmac.init(SecretKeySpec(key, "HmacSHA256"))
    hmac.doFinal(s"billding-v1.${purpose.label}.$payload".getBytes(UTF_8))

  def sign[A: JsonEncoder](purpose: Purpose, value: A): String =
    val payload = encoder.encodeToString(value.toJson.getBytes(UTF_8))
    s"${purpose.prefix}$payload.${encoder.encodeToString(mac(purpose, payload))}"

  def verify[A: JsonDecoder](purpose: Purpose, token: String): Either[String, A] =
    if !token.startsWith(purpose.prefix) then Left(s"not a ${purpose.label} value")
    else
      token.stripPrefix(purpose.prefix).split('.') match
        case Array(payload, signature) =>
          val provided = scala.util.Try(decoder.decode(signature)).getOrElse(Array.emptyByteArray)
          if !MessageDigest.isEqual(mac(purpose, payload), provided) then Left(s"bad ${purpose.label} signature")
          else
            scala.util.Try(new String(decoder.decode(payload), UTF_8)).toEither.left.map(_ => "bad encoding")
              .flatMap(_.fromJson[A])
        case _ => Left(s"malformed ${purpose.label} value")

object Signer:
  private val random = SecureRandom()

  /** RFC 7636 S256: `BASE64URL(SHA256(ASCII(verifier)))`. */
  def pkceChallenge(verifier: String): String =
    Base64.getUrlEncoder.withoutPadding.encodeToString(MessageDigest.getInstance("SHA-256").digest(verifier.getBytes(UTF_8)))

  private val VerifierPattern = "^[A-Za-z0-9._~-]{43,128}$".r

  def pkceMatches(verifier: String, challenge: String): Boolean =
    VerifierPattern.matches(verifier) &&
      MessageDigest.isEqual(pkceChallenge(verifier).getBytes(UTF_8), challenge.getBytes(UTF_8))

  def randomNonce(): String =
    val bytes = new Array[Byte](16)
    random.nextBytes(bytes)
    Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)

/** The signed payloads. Times are epoch seconds. */
final case class CentralSession(email: String, expiresAt: Long) derives JsonCodec

/** A sign-in in progress. `app` is empty when someone signs in on the auth server directly.
  * `browserNonce` is also set as a cookie on the auth server: finishing the sign-in needs both,
  * so a link made elsewhere can't sign someone into an account of the link maker's (login CSRF).
  */
final case class PendingLogin(
  app: Option[AppReturn],
  expiresAt: Long,
  browserNonce: String,
  /** An MCP authorization (a path on the auth server, `/oauth/authorize?...`) to resume after. */
  resume: Option[String] = None,
) derives JsonCodec

/** Where to send someone once they are signed in: an app's callback, with the app's own state. */
final case class AppReturn(app: String, redirectUri: String, state: String) derives JsonCodec

final case class SignInCode(email: String, app: String, redirectUri: String, expiresAt: Long, nonce: String) derives JsonCodec

final case class AppSession(email: String, app: String, expiresAt: Long) derives JsonCodec

/** `nonce` is also set as a cookie on the app, so a callback only completes in the browser that
  * started the sign-in.
  */
final case class AppState(returnTo: String, nonce: String, expiresAt: Long) derives JsonCodec

final case class CsrfToken(email: String, expiresAt: Long) derives JsonCodec

/** A client registered with Dynamic Client Registration (RFC 7591): its client_id is this, signed. */
final case class RegisteredClient(redirectUris: List[String], clientName: Option[String]) derives JsonCodec

/** An MCP authorization on the consent page. `resource` is one app's MCP URL. */
final case class McpConsentRequest(
  email: String,
  clientId: String,
  clientName: String,
  redirectUri: String,
  codeChallenge: String,
  resource: String,
  app: String,
  scope: Option[String],
  state: Option[String],
  expiresAt: Long,
  /** Also set as a cookie on the consent page, so only the browser shown it can approve. */
  browserNonce: String,
) derives JsonCodec

final case class McpCode(
  email: String,
  clientId: String,
  redirectUri: String,
  codeChallenge: String,
  resource: String,
  scope: Option[String],
  expiresAt: Long,
  nonce: String,
  writes: Option[Set[String]] = None,
  location: Option[Boolean] = None,
) derives JsonCodec

/** What an MCP access or refresh token says: who, through which client, for which app's MCP. */
final case class McpGrant(email: String, clientId: String, resource: String, scope: Option[String], expiresAt: Long,
  writes: Option[Set[String]] = None, location: Option[Boolean] = None) derives JsonCodec

/** A sign-in link sent to `email`: finishes the sign-in it was asked for (an app, or an MCP
  * authorization to resume), once, before it expires. `browserNonce` is the asking browser's
  * sign-in cookie, to tell whether the link was opened there or somewhere else.
  */
final case class EmailLink(
  email: String,
  app: Option[AppReturn],
  resume: Option[String],
  expiresAt: Long,
  nonce: String,
  browserNonce: String,
) derives JsonCodec
