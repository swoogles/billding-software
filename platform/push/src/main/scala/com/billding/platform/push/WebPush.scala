package com.billding.platform.push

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
import scala.util.{Try, Using}
import zio.*

/** Payload-free Web Push (VAPID). The request carries no body, so nothing about the person
  * reaches the push service or the lock screen: the app's service worker shows the generic wording
  * set in its `WebApp` (`WebApp.PushNotice`). Only the big browser push services are allowed
  * ([[WebPush.valid]]), so a stored endpoint can't make the server call anything else.
  *
  * {{{
  * push <- WebPush.load(ds, "myapp", vault, context.publicUrl)   // keys kept in the app's push_key table
  * _    <- push.send(endpoint)
  * }}}
  * For "notify these people" see [[PushSubscriptions]] and [[Pusher]].
  */
final class WebPush(val publicKey: String, key: PrivateKey, subject: String):
  private lazy val client = HttpClient.newBuilder().connectTimeout(5.seconds).build()

  /** The request [[send]] makes: empty, signed for the endpoint's origin, an hour to live. */
  def request(endpoint: String, now: Instant): HttpRequest =
    require(WebPush.valid(endpoint))
    val url = URI.create(endpoint)
    val header = WebPush.encode("""{"typ":"JWT","alg":"ES256"}""".getBytes(UTF_8))
    val claims = s"""{"aud":"https://${url.getHost}","exp":${now.getEpochSecond + 3600},"sub":${WebPush.quote(subject)}}"""
    val unsigned = header + "." + WebPush.encode(claims.getBytes(UTF_8))
    val signer = Signature.getInstance("SHA256withECDSAinP1363Format")
    signer.initSign(key)
    signer.update(unsigned.getBytes(UTF_8))
    val token = unsigned + "." + WebPush.encode(signer.sign())
    HttpRequest.newBuilder(url).timeout(10.seconds).header("TTL", "600")
      .header("Authorization", s"vapid t=$token, k=$publicKey")
      .POST(HttpRequest.BodyPublishers.noBody()).build()

  /** Fails with [[WebPush.Gone]] when the browser dropped the subscription (404/410). */
  def send(endpoint: String): Task[Unit] = ZIO.attemptBlocking {
    val status = client.send(request(endpoint, Instant.now()), HttpResponse.BodyHandlers.discarding()).statusCode()
    if status == 404 || status == 410 then throw WebPush.Gone(status)
    if status / 100 != 2 then throw IllegalStateException(s"Push service declined the notification ($status)")
  }

object WebPush:
  /** The subscription no longer exists: forget it. */
  final case class Gone(status: Int) extends Exception(s"Push subscription is gone ($status)")

  private def encode(b: Array[Byte]) = Base64.getUrlEncoder.withoutPadding.encodeToString(b)
  private def quote(s: String) = "\"" + s.flatMap {
    case '"'  => "\\\""
    case '\\' => "\\\\"
    case c if c < ' ' => f"\\u${c.toInt}%04x"
    case c => c.toString
  } + "\""

  /** The push services of Chrome/Android, Firefox and Safari/iOS. */
  val hosts = Set("fcm.googleapis.com", "updates.push.services.mozilla.com", "web.push.apple.com")

  def valid(endpoint: String): Boolean =
    endpoint.length <= 4096 && Try(URI.create(endpoint)).toOption.exists { u =>
      u.getScheme == "https" && hosts.contains(u.getRawAuthority) && u.getFragment == null &&
        u.getRawPath.length > 1 && u.normalize() == u
    }

  /** The app's signing keys, made on first start and kept in its `push_key` table, so the
    * applicationServerKey stays the same through redeploys and subscriptions stay valid. The
    * private key is sealed in `vault` (label "vapid"). The app's migrations create the table:
    * {{{
    * CREATE TABLE push_key (singleton boolean PRIMARY KEY CHECK (singleton), public_key bytea NOT NULL, private_key bytea NOT NULL);
    * }}}
    * With `replaceUnreadable`, keys the vault can't open (its key was replaced) are thrown away
    * and new ones made, logged as a warning; otherwise that fails.
    */
  def load(ds: DataSource, app: String, vault: Vault, subject: String, replaceUnreadable: Boolean = false): Task[WebPush] =
    Sql(ds, app).tx("push-keys") { c =>
      def run[A](sql: String, args: Any*)(f: java.sql.PreparedStatement => A): A =
        Using.resource(c.prepareStatement(sql)) { p =>
          args.zipWithIndex.foreach((a, i) => p.setObject(i + 1, a))
          f(p)
        }
      def insert(): Unit =
        val generator = KeyPairGenerator.getInstance("EC")
        generator.initialize(ECGenParameterSpec("secp256r1"))
        val pair = generator.generateKeyPair()
        val point = pair.getPublic.asInstanceOf[ECPublicKey].getW
        def coordinate(n: java.math.BigInteger) = (new Array[Byte](32) ++ n.toByteArray).takeRight(32)
        val raw = Array[Byte](4) ++ coordinate(point.getAffineX) ++ coordinate(point.getAffineY)
        run("INSERT INTO push_key VALUES(true,?,?) ON CONFLICT DO NOTHING", raw, vault.seal("vapid", pair.getPrivate.getEncoded))(_.executeUpdate())
      def read(): (Array[Byte], Try[Array[Byte]]) =
        run("SELECT public_key,private_key FROM push_key") { p =>
          val rs = p.executeQuery()
          rs.next()
          (rs.getBytes(1), Try(vault.open("vapid", rs.getBytes(2))))
        }
      insert()
      val first = read()
      val replaced = first._2.isFailure && replaceUnreadable
      if replaced then
        run("DELETE FROM push_key")(_.executeUpdate())
        insert()
      val (public, opened) = if replaced then read() else first
      (new WebPush(encode(public), KeyFactory.getInstance("EC").generatePrivate(PKCS8EncodedKeySpec(opened.get)), subject), replaced)
    }.tap { (_, replaced) =>
      (ZIO.logWarning(s"$app push keys couldn't be read with this vault key; made new ones (everyone turns notifications on again)")
        @@ ZIOAspect.annotated("stage" -> s"$app-push-keys", "app" -> app)).when(replaced)
    }.map(_._1)
