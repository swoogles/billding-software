package com.billding.platform.hosting

import zio.test.*

object SettingsSpec extends ZIOSpecDefault:
  def spec = suite("Settings")(
    test("a clean value has no problems") {
      assertTrue(Settings.problems("xoxb-123").isEmpty)
    },
    test("pasting mistakes are named, never the value") {
      assertTrue(
        Settings.problems("") == List("empty"),
        Settings.problems(" secret ") == List("leading or trailing whitespace"),
        Settings.problems("\"secret\"") == List("wrapped in quotes"),
        Settings.problems("secret\r").contains("contains a carriage return"),
      )
    },
    test("reads return the value as it is, and the map still works as a map") {
      val env = Settings.checked("test", Map("A" -> " a ", "B" -> "b"))
      assertTrue(env.get("A").contains(" a "), env.getOrElse("C", "c") == "c", env.contains("B"), env.size == 2)
    },
    test("each variable's problems are logged once, by name") {
      val env = Settings.checked("test", Map("TOKEN" -> " x"))
      env.get("TOKEN"); env.get("TOKEN")
      for
        _    <- env.logProblems
        logs <- ZTestLogger.logOutput
      yield assertTrue(logs.map(_.message()) == List("test setting TOKEN: leading or trailing whitespace"), !logs.exists(_.message().contains(" x")))
    },
  )
