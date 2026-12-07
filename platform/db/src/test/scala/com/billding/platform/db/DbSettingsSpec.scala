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
  )
