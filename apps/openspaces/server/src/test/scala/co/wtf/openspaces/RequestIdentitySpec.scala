package co.wtf.openspaces

import co.wtf.openspaces.auth.RequestIdentity
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*
import zio.test.*

object RequestIdentitySpec extends ZIOSpecDefault:
  def spec = suite("RequestIdentity")(
    test("a central grant is applied before the request runs, and only for people the gate marked granted") {
      for
        applied <- Ref.make(List.empty[String])
        routes   = RequestIdentity.middleware(
                     Routes(Method.GET / "" -> handler(Response.ok)),
                     onGranted = p => applied.update(_ :+ Person.unwrap(p)),
                   )
        _       <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "granted@example.com", None, granted = true))
        _       <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "pending@example.com", None))
        _       <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "dev@example.com", Some("octodev"), granted = true))
        result  <- applied.get
      yield assertTrue(result == List("granted@example.com", "octodev"))
    },
    test("people still waiting ask for access on their responses; granted people don't") {
      val routes = RequestIdentity.middleware(Routes(Method.GET / "" -> handler(Response.ok)), isPending = _ => ZIO.succeed(true))
      for
        waiting <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "pending@example.com", None))
        granted <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "granted@example.com", None, granted = true))
      yield assertTrue(
        waiting.headers.get(SignedInUser.AccessRequestHeader).contains("1"),
        granted.headers.get(SignedInUser.AccessRequestHeader).isEmpty,
      )
    },
  )
