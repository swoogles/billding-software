package com.billding.platform.push

import java.nio.charset.StandardCharsets.UTF_8
import java.security.SecureRandom
import java.util.Base64
import javax.crypto.{Cipher, Mac}
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}
import scala.util.Try

/** AES-GCM with a 32-byte key that lives outside Postgres. Each ciphertext is bound to a label
  * (its owner and purpose, e.g. "push:ana@example.com"), so one row's bytes can't be passed off
  * as another's. Help keeps everything personal in one (HELP_DATA_KEY); [[WebPush]] seals its
  * private signing key and every subscription with one.
  */
final class Vault(key: Array[Byte]):
  require(key.length == 32)
  private val secret = SecretKeySpec(key, "AES")
  private val random = SecureRandom()

  private def cipher(mode: Int, label: String, iv: Array[Byte]) =
    val c = Cipher.getInstance("AES/GCM/NoPadding")
    c.init(mode, secret, GCMParameterSpec(128, iv))
    c.updateAAD(label.getBytes(UTF_8))
    c

  def seal(label: String, data: Array[Byte]): Array[Byte] =
    val iv = new Array[Byte](12)
    random.nextBytes(iv)
    iv ++ cipher(Cipher.ENCRYPT_MODE, label, iv).doFinal(data)

  def open(label: String, data: Array[Byte]): Array[Byte] =
    cipher(Cipher.DECRYPT_MODE, label, data.take(12)).doFinal(data.drop(12))

object Vault:
  /** A vault for an app with no key of its own, derived from the host's AUTH_SIGNING_KEY (always
    * set, or the host doesn't start) and the app's name, so it needs no new secret: HMAC-SHA256 of
    * "billding vault:<app>" under that key. Each app gets a different key. Replacing
    * AUTH_SIGNING_KEY makes what was sealed unreadable; [[WebPush.load]] with `replaceUnreadable`
    * then starts over with new keys (people turn notifications on again). None when the setting
    * is missing or not base64 of at least 32 bytes.
    */
  def derived(env: Map[String, String], app: String): Option[Vault] =
    env.get("AUTH_SIGNING_KEY").flatMap(raw => Try(Base64.getDecoder.decode(raw.trim)).toOption).filter(_.length >= 32).map { key =>
      val mac = Mac.getInstance("HmacSHA256")
      mac.init(SecretKeySpec(key, "HmacSHA256"))
      Vault(mac.doFinal(s"billding vault:$app".getBytes(UTF_8)))
    }
