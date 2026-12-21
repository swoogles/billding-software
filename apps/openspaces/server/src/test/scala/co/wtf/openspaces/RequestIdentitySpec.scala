package co.wtf.openspaces

import co.wtf.openspaces.auth.{Access, RequestIdentity}
import com.billding.platform.hosting.SignedInUser
import zio.*
import zio.http.*
import zio.test.*

object RequestIdentitySpec extends ZIOSpecDefault:
  /** Answers with what the request saw: who, and what they may do. */
  private val probe = RequestIdentity.middleware(
    Routes(Method.GET / "" -> handler(
      RequestIdentity.current.get.zip(RequestIdentity.access.get).map((who, may) =>
        Response.text(s"${who.fold("nobody")(Person.unwrap)} granted=${may.granted} admin=${may.admin}"))
    ))
  )

  private def as(email: String, login: Option[String], granted: Boolean = false, admin: Boolean = false) =
    probe.runZIO(SignedInUser.claim(Request.get(URL.root), email, login, granted = granted, admin = admin))

  def spec = suite("RequestIdentity")(
    test("the request sees what central sign-in granted, under the name OpenSpaces knows them by") {
      for
        granted <- as("granted@example.com", None, granted = true).flatMap(_.body.asString)
        pending <- as("pending@example.com", None).flatMap(_.body.asString)
        github  <- as("dev@example.com", Some("octodev"), granted = true).flatMap(_.body.asString)
        nobody  <- probe.runZIO(Request.get(URL.root)).flatMap(_.body.asString)
      yield assertTrue(
        granted == "granted@example.com granted=true admin=false",
        pending == "pending@example.com granted=false admin=false",
        github == "octodev granted=true admin=false",
        nobody == "nobody granted=false admin=false",
      )
    },
    test("a site admin may take part and run the event, granted or not") {
      for body <- as("boss@example.com", Some("bossy"), admin = true).flatMap(_.body.asString)
      yield assertTrue(body == "bossy granted=true admin=true")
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
    test("people without a grant ask for access on their responses; granted people and admins don't") {
      for
        waiting <- as("pending@example.com", None)
        granted <- as("granted@example.com", None, granted = true)
        admin   <- as("boss@example.com", None, admin = true)
        nobody  <- probe.runZIO(Request.get(URL.root))
      yield assertTrue(
        waiting.headers.get(SignedInUser.AccessRequestHeader).contains("1"),
        granted.headers.get(SignedInUser.AccessRequestHeader).isEmpty,
        admin.headers.get(SignedInUser.AccessRequestHeader).isEmpty,
        nobody.headers.get(SignedInUser.AccessRequestHeader).isEmpty,
      )
    },
    test("socket actions: taking part needs a grant, running the event needs an admin") {
      val vote   = co.wtf.openspaces.discussions.DiscussionAction.Vote(TopicId(1), co.wtf.openspaces.discussions.Feedback(Person("a"), co.wtf.openspaces.discussions.VotePosition.Interested))
      val delete = co.wtf.openspaces.discussions.DiscussionAction.Delete(TopicId(1), Person("a"))
      assertTrue(
        SessionService.isAuthorizedFor(Access(granted = true, admin = false), vote),
        !SessionService.isAuthorizedFor(Access(granted = true, admin = false), delete),
        !SessionService.isAuthorizedFor(Access.none, vote),
        SessionService.isAuthorizedFor(Access(granted = true, admin = true), delete),
      )
    },
  )
