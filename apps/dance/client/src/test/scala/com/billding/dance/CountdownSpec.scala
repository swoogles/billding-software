package com.billding.dance

import com.billding.dance.Main.When.{countdownShow, ms}
import zio.test.*

object CountdownSpec extends ZIOSpecDefault:
  private def showAt(local: String) = countdownShow(ms(local + ":00-07:00")).map(_.id)

  def spec = suite("Show countdown in Mountain time")(
    test("opening night stays up after the call") {
      assertTrue(
        showAt("2027-02-17T23:59").contains("opening"),
        showAt("2027-02-18T20:00").contains("opening"),
        showAt("2027-02-19T00:00").contains("show-2"),
      )
    },
    test("the matinee gives way to the finale after its call, then wraps at midnight") {
      assertTrue(
        showAt("2027-02-20T14:44").contains("matinee"),
        showAt("2027-02-20T14:45").contains("finale"),
        showAt("2027-02-20T23:59").contains("finale"),
        showAt("2027-02-21T00:00").isEmpty,
      )
    },
  )
