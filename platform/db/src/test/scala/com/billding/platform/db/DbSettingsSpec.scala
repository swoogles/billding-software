package com.billding.platform.db

import zio.test.*

object DbSettingsSpec extends ZIOSpecDefault:
  def spec = suite("DbSettings")(
    test("inSchema points unqualified names at the schema, keeping existing parameters") {
      val plain  = DbSettings("jdbc:postgresql://localhost:5432/billding", "u", "p").inSchema("distributed_discussion")
      val params = DbSettings.parseDatabaseUrl("postgres://u:p@db.example.com/app?sslmode=require").toOption.get.inSchema("dd")
      assertTrue(
        plain.jdbcUrl == "jdbc:postgresql://localhost:5432/billding?currentSchema=distributed_discussion",
        params.jdbcUrl == "jdbc:postgresql://db.example.com:5432/app?sslmode=require&currentSchema=dd",
      )
    },
    test("inSchema refuses anything but a plain schema name") {
      assertTrue(scala.util.Try(DbSettings("jdbc:postgresql://h/d", "u", "p").inSchema("x&ssl=false")).isFailure)
    },
  )
