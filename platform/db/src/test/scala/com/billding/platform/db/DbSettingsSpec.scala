package com.billding.platform.db

import zio.test.*

object DbSettingsSpec extends ZIOSpecDefault:
  def spec = suite("DbSettings")(
    test("inSchema names the schema and leaves the URL alone (Neon's proxy drops currentSchema)") {
      val settings = DbSettings.parseDatabaseUrl("postgres://u:p@db.example.com/app?sslmode=require").toOption.get.inSchema("dd")
      assertTrue(settings.schema.contains("dd"), settings.jdbcUrl == "jdbc:postgresql://db.example.com:5432/app?sslmode=require")
    },
    test("inSchema refuses anything but a plain schema name") {
      assertTrue(scala.util.Try(DbSettings("jdbc:postgresql://h/d", "u", "p").inSchema("x&ssl=false")).isFailure)
    },
    test("Heroku-style URL with explicit port") {
      assertTrue(
        DbSettings.parseDatabaseUrl("postgres://alice:s3cret@db.example.com:5433/sticky") ==
          Right(DbSettings("jdbc:postgresql://db.example.com:5433/sticky", "alice", "s3cret")),
      )
    },
    test("Neon-style URL: postgresql scheme, no port, sslmode kept") {
      assertTrue(
        DbSettings.parseDatabaseUrl("postgresql://neondb_owner:abc123@ep-cool-name-123456.us-east-2.aws.neon.tech/neondb?sslmode=require") ==
          Right(DbSettings("jdbc:postgresql://ep-cool-name-123456.us-east-2.aws.neon.tech:5432/neondb?sslmode=require", "neondb_owner", "abc123")),
      )
    },
    test("percent-encoded credentials are decoded") {
      assertTrue(
        DbSettings.parseDatabaseUrl("postgres://bob:p%40ss%3Aword@localhost/db").map(c => (c.user, c.password)) == Right(("bob", "p@ss:word")),
      )
    },
    test("errors never echo the password") {
      val result = DbSettings.fromEnv(Map("DATABASE_URL" -> "mysql://carol:topsecret@host/db"))
      assertTrue(result.isLeft, !result.left.exists(_.contains("topsecret")))
    },
    test("a missing password is refused") {
      assertTrue(DbSettings.parseDatabaseUrl("postgres://dave@host/db").isLeft)
    },
  )
