package com.billding.platform.hosting

import zio.test.*

import java.time.Instant

object ObjectStoreSpec extends ZIOSpecDefault:
  def spec = suite("The bucket")(
    test("presigned URLs match AWS's published example") {
      // docs.aws.amazon.com/AmazonS3/latest/API/sigv4-query-string-auth.html
      val config = ObjectStore.Config("AKIAIOSFODNN7EXAMPLE", "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY",
        "https://s3.amazonaws.com", "us-east-1", "examplebucket")
      val store = ObjectStore(config, "unused", () => Instant.parse("2013-05-24T00:00:00Z"))
      val url = store.presign("GET", "test.txt", 86400)
      assertTrue(
        url.startsWith("https://examplebucket.s3.amazonaws.com/test.txt?X-Amz-Algorithm=AWS4-HMAC-SHA256"),
        url.endsWith("X-Amz-Signature=aeeed9bbccd4d02ee5c0109b86d86835f995330da4c265957d157751f604d404"),
      )
    },
    test("the bucket is optional, but not half set up") {
      val all = Map("AWS_ACCESS_KEY_ID" -> "a", "AWS_SECRET_ACCESS_KEY" -> "s", "AWS_ENDPOINT_URL_S3" -> "https://fly.storage.tigris.dev",
        "AWS_REGION" -> "auto", "BUCKET_NAME" -> "b")
      assertTrue(
        ObjectStore.fromEnv(Map.empty) == Right(None),
        ObjectStore.fromEnv(all).toOption.flatten.map(_.bucket).contains("b"),
        ObjectStore.fromEnv(all - "BUCKET_NAME").left.toOption.exists(_.contains("BUCKET_NAME")),
      )
    },
  )
