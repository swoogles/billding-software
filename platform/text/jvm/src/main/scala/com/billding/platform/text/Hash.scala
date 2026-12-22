package com.billding.platform.text

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

/** Fingerprints of things, and the ways they're written down. */
object Hash:
  def sha256(bytes: Array[Byte]): Array[Byte] = MessageDigest.getInstance("SHA-256").digest(bytes)
  def sha256(text: String): Array[Byte]       = sha256(text.getBytes(UTF_8))

  /** HMAC-SHA256: a fingerprint only someone with the key can make. */
  def hmac(key: Array[Byte], text: String): Array[Byte] =
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(SecretKeySpec(key, "HmacSHA256"))
    mac.doFinal(text.getBytes(UTF_8))

  /** 16 hex digits that change when the content does: a version, a file name, an opaque id. */
  def short(bytes: Array[Byte]): String = hex(sha256(bytes).take(8))
  def short(text: String): String       = short(text.getBytes(UTF_8))

  def hex(bytes: Array[Byte]): String = java.util.HexFormat.of().formatHex(bytes)

  /** Base64 that's safe in a URL or a cookie, without the = at the end. */
  def base64Url(bytes: Array[Byte]): String = Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)

/** Values nobody can guess: keys, invite links, one-time states. */
object Secret:
  private val random = SecureRandom()

  /** `bytes` random bytes, URL-safe: 32 make a key (43 characters), 16 a nonce. */
  def token(bytes: Int = 32): String =
    val b = new Array[Byte](bytes)
    random.nextBytes(b)
    Hash.base64Url(b)

  /** `n` random characters from `letters`, for a code someone reads and types. */
  def code(n: Int, letters: String): String = Seq.fill(n)(letters.charAt(random.nextInt(letters.length))).mkString

  /** Whether they're the same, taking as long either way, so timing says nothing about a secret. */
  def same(a: Array[Byte], b: Array[Byte]): Boolean = MessageDigest.isEqual(a, b)
  def same(a: String, b: String): Boolean           = same(a.getBytes(UTF_8), b.getBytes(UTF_8))
