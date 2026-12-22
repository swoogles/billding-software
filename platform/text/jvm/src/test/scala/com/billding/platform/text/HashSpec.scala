package com.billding.platform.text

import zio.test.*

object HashSpec extends ZIOSpecDefault:
  def spec = suite("Hash and Secret")(
    test("known fingerprints, written the usual ways") {
      assertTrue(
        Hash.hex(Hash.sha256("abc")) == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
        Hash.short("abc") == "ba7816bf8f01cfea",
        // RFC 7636's example
        Hash.base64Url(Hash.sha256("dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")) == "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM",
        // RFC 4231's second case
        Hash.hex(Hash.hmac("Jefe".getBytes, "what do ya want for nothing?")) == "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843",
      )
    },
    test("tokens are URL-safe, the right length and never the same") {
      val tokens = List.fill(50)(Secret.token())
      assertTrue(tokens.distinct.size == 50, tokens.forall(_.matches("[A-Za-z0-9_-]{43}")), Secret.token(16).length == 22,
        Secret.code(6, "AB").matches("[AB]{6}"), Secret.same("a", "a"), !Secret.same("a", "ab"))
    },
  )
