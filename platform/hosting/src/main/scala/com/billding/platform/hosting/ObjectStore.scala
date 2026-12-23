package com.billding.platform.hosting

import com.billding.platform.text.*
import zio.*

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.security.MessageDigest
import java.time.{Duration as Timeout, Instant, ZoneOffset}
import java.time.format.DateTimeFormatter

/** A private S3-compatible bucket (Tigris on Fly), reached only through presigned URLs (AWS
  * Signature V4, query-string form): browsers upload and download with them directly, and the
  * server uses them for its own reads and writes. `prefix` keeps local runs apart from production.
  */
final class ObjectStore(val config: ObjectStore.Config, val prefix: String, clock: () => Instant = () => Instant.now()):
  import ObjectStore.*

  def key(parts: String*): String = (prefix +: parts).mkString("/")

  private val host = s"${config.bucket}.${URI.create(config.endpoint).getHost}"

  /** A URL that does `method` on `key` (with `query`, e.g. "cors") for `seconds`. */
  def presign(method: String, key: String, seconds: Int, query: Map[String, String] = Map.empty): String =
    val now = clock()
    val amzDate = AmzDate.format(now.atOffset(ZoneOffset.UTC))
    val date = amzDate.take(8)
    val scope = s"$date/${config.region}/s3/aws4_request"
    val path = "/" + key.split("/").map(encode).mkString("/")
    val params = query ++ Map(
      "X-Amz-Algorithm"     -> "AWS4-HMAC-SHA256",
      "X-Amz-Credential"    -> s"${config.accessKey}/$scope",
      "X-Amz-Date"          -> amzDate,
      "X-Amz-Expires"       -> seconds.toString,
      "X-Amz-SignedHeaders" -> "host",
    )
    val canonicalQuery = params.toList.map((k, v) => encode(k) -> encode(v)).sorted.map((k, v) => s"$k=$v").mkString("&")
    val canonical = List(method, path, canonicalQuery, s"host:$host", "", "host", "UNSIGNED-PAYLOAD").mkString("\n")
    val toSign = List("AWS4-HMAC-SHA256", amzDate, scope, Hash.hex(Hash.sha256(canonical.getBytes(UTF_8)))).mkString("\n")
    val signingKey = List(date, config.region, "s3", "aws4_request")
      .foldLeft(("AWS4" + config.secretKey).getBytes(UTF_8))((k, part) => Hash.hmac(k, part))
    s"https://$host$path?$canonicalQuery&X-Amz-Signature=${Hash.hex(Hash.hmac(signingKey, toSign))}"

  /** The object's size, if it's there. */
  def size(key: String): Task[Option[Long]] =
    send(HttpRequest.newBuilder(URI.create(presign("HEAD", key, 300))).method("HEAD", HttpRequest.BodyPublishers.noBody()),
      HttpResponse.BodyHandlers.discarding(), "head", Small).map { res =>
      Option.when(res.statusCode() == 200)(res.headers().firstValueAsLong("Content-Length").orElse(0L))
    }

  def download(key: String, to: Path): Task[Unit] =
    send(HttpRequest.newBuilder(URI.create(presign("GET", key, 3600))).GET(), HttpResponse.BodyHandlers.ofFile(to), "download")
      .flatMap(ok("download"))

  def upload(from: Path, key: String, contentType: String): Task[Unit] =
    send(HttpRequest.newBuilder(URI.create(presign("PUT", key, 3600))).header("Content-Type", contentType)
      .PUT(HttpRequest.BodyPublishers.ofFile(from)), HttpResponse.BodyHandlers.discarding(), "upload")
      .flatMap(ok("upload"))

  /** A small file's bytes, if it's there. */
  def read(key: String): Task[Option[Array[Byte]]] =
    send(HttpRequest.newBuilder(URI.create(presign("GET", key, 300))).GET(), HttpResponse.BodyHandlers.ofByteArray(), "read", Small)
      .flatMap(res => if res.statusCode() == 404 then ZIO.none else ok("read")(res).as(Some(res.body())))

  def put(key: String, bytes: Array[Byte], contentType: String): Task[Unit] =
    send(HttpRequest.newBuilder(URI.create(presign("PUT", key, 300))).header("Content-Type", contentType)
      .PUT(HttpRequest.BodyPublishers.ofByteArray(bytes)), HttpResponse.BodyHandlers.discarding(), "put", Small)
      .flatMap(ok("put"))

  /** Fine if it's already gone. */
  def delete(key: String): Task[Unit] =
    send(HttpRequest.newBuilder(URI.create(presign("DELETE", key, 300))).DELETE(), HttpResponse.BodyHandlers.discarding(), "delete", Small)
      .flatMap(res => ok("delete")(res).unless(res.statusCode() == 404).unit)

  /** Lets these sites' pages PUT uploads and GET downloads straight from the bucket. */
  def allowBrowsers(origins: List[String]): Task[Unit] =
    val rules = origins.map(o => s"<AllowedOrigin>$o</AllowedOrigin>").mkString
    val xml = s"""<CORSConfiguration><CORSRule>$rules<AllowedMethod>GET</AllowedMethod><AllowedMethod>PUT</AllowedMethod><AllowedMethod>HEAD</AllowedMethod><AllowedHeader>*</AllowedHeader><ExposeHeader>Content-Length</ExposeHeader><ExposeHeader>ETag</ExposeHeader><MaxAgeSeconds>3600</MaxAgeSeconds></CORSRule></CORSConfiguration>"""
    val body = xml.getBytes(UTF_8)
    val md5 = java.util.Base64.getEncoder.encodeToString(MessageDigest.getInstance("MD5").digest(body))
    val url = presign("PUT", "", 300, Map("cors" -> ""))
    send(HttpRequest.newBuilder(URI.create(url)).header("Content-MD5", md5).header("Content-Type", "application/xml")
      .PUT(HttpRequest.BodyPublishers.ofByteArray(body)), HttpResponse.BodyHandlers.ofString(), "cors")
      .flatMap(ok("cors"))

  private def ok[A](stage: String)(res: HttpResponse[A]): Task[Unit] =
    if res.statusCode() / 100 == 2 then ZIO.unit else ZIO.fail(Failed(stage, res.statusCode()))

  private def send[A](req: HttpRequest.Builder, handler: HttpResponse.BodyHandler[A], stage: String, within: Timeout = Large): Task[HttpResponse[A]] =
    ZIO.attemptBlockingInterrupt(client.send(req.timeout(within).build(), handler))
      .mapError(e => Failed(stage, 0, Option(e.getMessage).getOrElse(e.getClass.getSimpleName)))

object ObjectStore:
  final case class Config(accessKey: String, secretKey: String, endpoint: String, region: String, bucket: String)

  /** Never includes a URL: presigned ones are credentials. */
  final case class Failed(stage: String, status: Int, detail: String = "")
      extends Exception(s"Bucket request failed at $stage (status $status)${if detail.isEmpty then "" else s": $detail"}")

  /** The bucket `fly storage create` attached to the app, if it did. */
  def fromEnv(env: Map[String, String]): Either[String, Option[Config]] =
    val names = List("AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY", "AWS_ENDPOINT_URL_S3", "AWS_REGION", "BUCKET_NAME")
    val values = names.map(n => n -> env.setting(n))
    values.collect { case (n, None) => n } match
      case missing if missing.size == names.size => Right(None)
      case Nil =>
        val List(a, s, e, r, b) = values.map(_._2.get): @unchecked
        if !e.startsWith("https://") then Left("AWS_ENDPOINT_URL_S3 must be an https:// URL")
        else Right(Some(Config(a, s, e, r, b)))
      case missing => Left(s"the bucket is half set up: missing ${missing.mkString(", ")}")

  /** How long moving a video may take, and a photo. */
  private val Large = Timeout.ofMinutes(30)
  private val Small = Timeout.ofSeconds(30)

  private lazy val client = HttpClient.newBuilder().connectTimeout(Timeout.ofSeconds(10)).build()
  private val AmzDate = DateTimeFormatter.ofPattern("yyyyMMdd'T'HHmmss'Z'")

  private def encode(s: String): String =
    java.net.URLEncoder.encode(s, UTF_8).replace("+", "%20").replace("*", "%2A").replace("%7E", "~")

