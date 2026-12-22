package com.billding.platform.hosting

import zio.*
import zio.test.*

import java.net.InetAddress

object CommandAndWebSpec extends ZIOSpecDefault:
  import PublicWeb.Problem

  def spec = suite("Command and PublicWeb")(
    test("a program's output, and why it failed") {
      for
        said   <- Command.text(List("echo", "hi"))
        failed <- Command.run(List("sh", "-c", "echo working; echo no such song >&2; exit 3")).flip
        absent <- Command.run(List("no-such-program-here")).flip
      yield assertTrue(said == "hi\n", failed.detail == "exit code 3\nno such song", absent.getMessage.contains("no-such-program-here"))
    },
    test("a program that takes too long is stopped") {
      for
        started <- Clock.nanoTime
        late    <- Command.run(List("sleep", "20"), timeout = 200.millis).flip
        ended   <- Clock.nanoTime
      yield assertTrue(late.detail.startsWith("took over"), (ended - started).nanos < 5.seconds)
    },
    test("only public web links are fetched") {
      def why(link: String) = PublicWeb.check(link).either.map(_.left.toOption)
      for
        nothing <- ZIO.foreach(List("not a link", "", "/recipes/1"))(why)
        other   <- why("ftp://example.com/a")
        local   <- ZIO.foreach(List("http://localhost:8080/", "http://127.0.0.1/", "http://[::1]/", "http://db.internal/", "http://169.254.169.254/latest", "http://intranet/"))(why)
      yield assertTrue(nothing.forall(_.contains(Problem.NotALink)), other.contains(Problem.NotWeb), local.forall(_.contains(Problem.NotPublic)))
    },
    test("private addresses") {
      def isPrivate(ip: String) = PublicWeb.isPrivate(InetAddress.getByName(ip))
      assertTrue(
        List("10.0.0.1", "192.168.1.1", "172.16.0.1", "127.0.0.1", "169.254.1.1", "100.64.0.1", "0.0.0.0", "::1", "fdaa::3", "fe80::1").forall(isPrivate),
        !List("8.8.8.8", "100.128.0.1", "2606:4700::1").exists(isPrivate),
      )
    },
  ) @@ TestAspect.withLiveClock
