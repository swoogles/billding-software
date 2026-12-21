package co.wtf.openspaces

import co.wtf.openspaces.auth.{AdminConfig, RequestIdentity}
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
    test("the name sign-in has for someone reaches OpenSpaces under their OpenSpaces name, accents and all") {
      for
        names  <- Ref.make(List.empty[(String, String)])
        routes  = RequestIdentity.middleware(
                    Routes(Method.GET / "" -> handler(Response.ok)),
                    onName = (p, n) => names.update(_ :+ (Person.unwrap(p) -> n)),
                  )
        _      <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "zoe@example.com", Some("zoe"), name = Some("Zoë Ångström")))
        _      <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "anon@example.com", None))
        result <- names.get
      yield assertTrue(result == List("zoe" -> "Zoë Ångström"))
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
    test("a central admin administers OpenSpaces under the name it knows them by; nobody else becomes one") {
      val admins = AdminConfig(Set("organizer"), "access-requests")
      val routes = RequestIdentity.middleware(Routes(Method.GET / "" -> handler(Response.ok)), onAdmin = p => admins.noteCentralAdmin(Person.unwrap(p)))
      for
        _ <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "boss@example.com", Some("bossy"), granted = true, admin = true))
        _ <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "chief@example.com", None, granted = true, admin = true))
        _ <- routes.runZIO(SignedInUser.claim(Request.get(URL.root), "guest@example.com", Some("guesty"), granted = true))
      yield assertTrue(
        admins.isAdmin("bossy"), admins.isAdmin("chief@example.com"), admins.isAdmin("organizer"),
        !admins.isAdmin("guesty"), !admins.isAdmin("guest@example.com"),
      )
    },
  )
