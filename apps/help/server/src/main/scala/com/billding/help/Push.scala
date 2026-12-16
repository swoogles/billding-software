package com.billding.help

import com.billding.platform.db.Sql
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.security.{KeyFactory, KeyPairGenerator, PrivateKey, Signature}
import java.security.interfaces.ECPublicKey
import java.security.spec.{ECGenParameterSpec, PKCS8EncodedKeySpec}
import java.time.Instant
import java.util.Base64
import javax.sql.DataSource
import scala.util.Try
import zio.*
import zio.json.*

/** Payload-free Web Push. Only the worker knows the generic wording. No feeling or card
  * is included in a notification, even when the phone is unlocked.
  */
final class Push(val publicKey: String, key: PrivateKey, subject: String):
  private lazy val client = HttpClient.newBuilder().connectTimeout(5.seconds).build()

  private[help] def request(endpoint: String, now: Instant): HttpRequest =
    require(Push.valid(endpoint))
    val url = URI.create(endpoint)
    val header = Push.encode("""{"typ":"JWT","alg":"ES256"}""".getBytes(UTF_8))
    val claims = s"""{"aud":"https://${url.getHost}","exp":${now.getEpochSecond + 3600},"sub":${subject.toJson}}"""
    val unsigned = header + "." + Push.encode(claims.getBytes(UTF_8))
    val signer = Signature.getInstance("SHA256withECDSAinP1363Format")
    signer.initSign(key)
    signer.update(unsigned.getBytes(UTF_8))
    val token = unsigned + "." + Push.encode(signer.sign())
    HttpRequest.newBuilder(url).timeout(10.seconds).header("TTL", "600")
      .header("Authorization", s"vapid t=$token, k=$publicKey")
      .POST(HttpRequest.BodyPublishers.noBody()).build()

  def send(endpoint: String): Task[Unit] = ZIO.attemptBlocking {
    val status = client.send(request(endpoint, Instant.now()), HttpResponse.BodyHandlers.discarding()).statusCode()
    if status / 100 != 2 then throw IllegalStateException("Push service declined the notification")
  }

object Push:
  private def encode(b: Array[Byte]) = Base64.getUrlEncoder.withoutPadding.encodeToString(b)
  private val hosts = Set("fcm.googleapis.com", "updates.push.services.mozilla.com", "web.push.apple.com")

  def valid(endpoint: String): Boolean =
    endpoint.length <= 4096 && Try(URI.create(endpoint)).toOption.exists { u =>
      u.getScheme == "https" && hosts.contains(u.getRawAuthority) && u.getFragment == null &&
        u.getRawPath.length > 1 && u.normalize() == u
    }

  // Keep a stable applicationServerKey through redeploys so subscriptions remain valid.
  def load(ds: DataSource, vault: Vault, subject: String): Task[Push] = Sql(ds, "help").tx("keys") { c =>
    val generator = KeyPairGenerator.getInstance("EC")
    generator.initialize(ECGenParameterSpec("secp256r1"))
    val pair = generator.generateKeyPair()
    val point = pair.getPublic.asInstanceOf[ECPublicKey].getW
    def coordinate(n: java.math.BigInteger) = (new Array[Byte](32) ++ n.toByteArray).takeRight(32)
    val raw = Array[Byte](4) ++ coordinate(point.getAffineX) ++ coordinate(point.getAffineY)
    Store.statement(c, "INSERT INTO push_key VALUES(true,?,?) ON CONFLICT DO NOTHING",
      raw, vault.seal("vapid", pair.getPrivate.getEncoded))(_.executeUpdate())
    Store.statement(c, "SELECT public_key,private_key FROM push_key") { p =>
      val rs = p.executeQuery()
      rs.next()
      val spec = PKCS8EncodedKeySpec(vault.open("vapid", rs.getBytes(2)))
      new Push(encode(rs.getBytes(1)), KeyFactory.getInstance("EC").generatePrivate(spec), subject)
    }
  }
