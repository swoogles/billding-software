package com.billding.platform.auth

import zio.*
import zio.http.*

import java.time.{Duration as JDuration, Instant, ZoneOffset}
import java.time.format.DateTimeFormatter

/** The admin's pages at auth.<domain>/admin: everyone who has signed in, who is asking to get into
  * what, and one switch per grant for each person. Everything is a tap; nothing needs typing,
  * except granting someone who hasn't signed in yet.
  *
  * People are addressed by a short hash of their email, so emails never appear in URLs or logs.
  */
final class AdminPages(core: AuthCore, centralEmail: Request => UIO[Option[String]]):
  import AuthCore.*
  import AdminPages.*

  val routes: Routes[Any, Response] = Routes(
    Method.GET / "admin"                                -> handler((r: Request) => home(r, notice = None)),
    Method.GET / "admin" / "people" / string("id")      -> handler((id: String, r: Request) => person(id, r)),
    Method.POST / "admin" / "grants"                    -> handler((r: Request) => changeGrant(r)),
    Method.POST / "admin" / "requests" / "dismiss"      -> handler((r: Request) => dismiss(r)),
  )

  // ---- What can be granted ----

  /** Every grant an admin can switch on, broadest first: everything, each group, each app. */
  def options: List[GrantOption] =
    val apps   = core.registeredApps.filterNot(_.name == Launcher.Name)
    val groups = apps.flatMap(_.groups).distinct.sorted
    GrantOption("all", "Everything", "Every app, including ones added later") ::
      groups.map(g =>
        GrantOption(s"group:$g", s"${g.capitalize} group", apps.filter(_.groups.contains(g)).map(_.displayName).sorted.mkString(", "))
      ) ++
      // Every app gets a switch, so a new app shows up here without anyone remembering to add it.
      apps.sortBy(_.displayName).map(app =>
        GrantOption(s"app:${app.name}", app.displayName,
          if !app.anyoneSignedIn then "Just this app"
          else if app.grantGives.nonEmpty then app.grantGives
          else "Anyone signed in can already open it")
      )

  private def describe(targets: Set[String]): String =
    if targets.isEmpty then "No access yet"
    else options.filter(o => targets.contains(o.target)).map(_.label).mkString(", ")

  // ---- Pages ----

  private def asAdmin(request: Request)(page: String => UIO[Response]): UIO[Response] =
    centralEmail(request).map(_.filter(core.isAdmin)).flatMap {
      case Some(admin) => page(admin)
      case None =>
        ZIO.succeed(Web.page("Not available", """<p>Sign in as an admin to manage access.</p><a class="button" href="/">Sign in</a>""", Status.Forbidden))
    }

  private def csrfField(admin: String): UIO[String] =
    core.now.map(t => s"""<input type="hidden" name="csrf" value="${Web.escape(core.signer.sign(Purpose.Csrf, CsrfToken(admin, t + PendingSeconds)))}">""")

  /** A one-tap form: hidden fields and a button. */
  private def button(action: String, csrf: String, fields: List[(String, String)], label: String, cls: String = ""): String =
    val hidden = fields.map((n, v) => s"""<input type="hidden" name="${Web.escape(n)}" value="${Web.escape(v)}">""").mkString
    s"""<form method="post" action="$action"${if cls.nonEmpty then s""" class="$cls"""" else ""}>$csrf$hidden<button type="submit">${Web.escape(label)}</button></form>"""

  private def home(request: Request, notice: Option[String]): UIO[Response] =
    asAdmin(request) { admin =>
      (for
        csrf     <- csrfField(admin)
        people   <- everyone
        requests <- core.identities.requests
        // Still waiting: kept out of a members-only app, or with no grant yet for a SignedIn app
        // that asked on their behalf (OpenSpaces' approval list).
        pending  <- ZIO.filter(requests)(r =>
                      core.app(r.app).fold(ZIO.succeed(false))(app =>
                        (if app.anyoneSignedIn then core.hasGrant(r.email, app) else core.allows(r.email, app)).map(!_)
                      )
                    )
        now      <- Clock.instant
      yield
        val asking =
          if pending.isEmpty then ""
          else
            "<h2>Asking to get in</h2>" + pending.map { r =>
              val app    = core.app(r.app)
              val name   = app.fold(r.app)(_.displayName)
              val grants =
                (s"app:${r.app}", s"Let into $name") :: app.toList.flatMap(_.groups.toList.sorted.map(g => (s"group:$g", s"Add to ${g.capitalize} group")))
              val back   = "/admin"
              s"""<div class="card"><strong>${Web.escape(r.email)}</strong><br>
                 |<span class="muted">wants $name · ${ago(r.requestedAt, now)}</span><br>
                 |${grants.map((target, label) => button("/admin/grants", csrf, List("action" -> "add", "email" -> r.email, "target" -> target, "back" -> back), label, "go")).mkString}
                 |${button("/admin/requests/dismiss", csrf, List("email" -> r.email, "app" -> r.app), "Dismiss")}
                 |</div>""".stripMargin
            }.mkString
        val list = people.map { p =>
          val access  = if core.isAdmin(p.email) then "Admin: everything" else describe(p.targets)
          val methods = p.methods.toList.sorted.map(methodLabel).mkString(", ")
          val seen    = p.lastSeen.fold("never signed in")(t => s"seen ${ago(t, now)}")
          s"""<a class="button person" href="/admin/people/${personId(p.email)}"><strong>${Web.escape(p.email)}</strong><br>
             |<span class="muted">${Web.escape(access)}<br>$seen${if methods.nonEmpty then s" · ${Web.escape(methods)}" else ""}</span></a>""".stripMargin
        }.mkString("\n")
        Web.page(
          "Who can use what",
          notice.fold("")(n => s"""<p class="notice">${Web.escape(n)}</p>""") +
            asking +
            s"""<h2>People</h2>
               |${if people.isEmpty then """<p class="muted">Nobody has signed in yet.</p>""" else list}
               |<details><summary>Let in someone who hasn't signed in yet</summary>
               |<form method="post" action="/admin/grants">$csrf
               |  <input type="hidden" name="action" value="add"><input type="hidden" name="back" value="/admin">
               |  <input type="email" name="email" placeholder="their email" required>
               |  ${options.map(o => s"""<label class="choice"><input type="radio" name="target" value="${Web.escape(o.target)}" required> ${Web.escape(o.label)}</label>""").mkString}
               |  <button type="submit">Grant</button>
               |</form></details>
               |<a class="button" href="/">Back</a>""".stripMargin,
        )
      ).catchAllCause(cause =>
        ZIO.logErrorCause("Couldn't load the admin page", cause) @@ ZIOAspect.annotated("stage", "admin") as
          Web.page("Something went wrong", "<p>Couldn't load who can use what. Check the logs.</p>", Status.ServiceUnavailable)
      )
    }

  private def person(id: String, request: Request): UIO[Response] =
    asAdmin(request) { admin =>
      (for
        csrf   <- csrfField(admin)
        found  <- everyone.map(_.find(p => personId(p.email) == id))
        now    <- Clock.instant
        page   <- found match
                    case None => ZIO.succeed(Web.page("Not found", """<p>Nobody by that link.</p><a class="button" href="/admin">Back to people</a>""", Status.NotFound))
                    case Some(p) =>
                      ZIO.filter(core.registeredApps.filterNot(_.name == Launcher.Name))(app => core.allows(p.email, app)).map { opens =>
                        val back = s"/admin/people/$id"
                        val about =
                          List(
                            Some(p.lastSeen.fold("Hasn't signed in yet")(t => s"Last signed in ${ago(t, now)}")),
                            Option.when(p.methods.nonEmpty)("with " + p.methods.toList.sorted.map(methodLabel).mkString(", ")),
                            p.githubLogin.map(l => s"GitHub: $l"),
                          ).flatten.map(Web.escape).mkString(" · ")
                        val switches =
                          if core.isAdmin(p.email) then """<p>An admin: can use everything (set by AUTH_ADMIN_EMAILS).</p>"""
                          else
                            options.map { o =>
                              val on = p.targets.contains(o.target)
                              s"""<div class="row"><div><strong>${Web.escape(o.label)}</strong><br><span class="muted">${Web.escape(o.detail)}</span></div>
                                 |${button("/admin/grants", csrf, List("action" -> (if on then "remove" else "add"), "email" -> p.email, "target" -> o.target, "back" -> back),
                                    if on then "On" else "Off", if on then "switch on" else "switch")}</div>""".stripMargin
                            }.mkString("\n")
                        val canOpen =
                          if opens.isEmpty then "Nothing yet." else opens.map(_.displayName).sorted.map(Web.escape).mkString(", ")
                        Web.page(
                          p.email,
                          s"""<p class="muted">$about</p>
                             |$switches
                             |<p class="muted">Can open now: $canOpen</p>
                             |<a class="button" href="/admin">Back to people</a>""".stripMargin,
                        )
                      }
      yield page).catchAllCause(cause =>
        ZIO.logErrorCause("Couldn't load a person", cause) @@ ZIOAspect.annotated("stage", "admin") as
          Web.page("Something went wrong", "<p>Couldn't load that person. Check the logs.</p>", Status.ServiceUnavailable)
      )
    }

  /** Everyone the admin may want to manage: whoever signed in, has a grant, or asked to get in. */
  private def everyone: Task[List[PersonView]] =
    for
      people   <- core.identities.people
      grants   <- core.grants.all
      requests <- core.identities.requests
    yield
      val byEmail  = people.map(p => p.email -> p).toMap
      val targets  = grants.groupMap(_.email)(_.target).view.mapValues(_.toSet).toMap
      val emails   = (people.map(_.email) ++ grants.map(_.email) ++ requests.map(_.email) ++ core.config.admins).distinct
      emails.map { email =>
        val p = byEmail.get(email)
        PersonView(email, p.fold(Set.empty[String])(_.methods), p.flatMap(_.githubLogin), p.map(_.lastSeen), targets.getOrElse(email, Set.empty))
      }.sortBy(v => (v.lastSeen.isEmpty, v.lastSeen.map(-_.toEpochMilli).getOrElse(0L), v.email))

  // ---- Changes ----

  private def validCsrf(admin: String, field: String => Option[String]): UIO[Boolean] =
    core.now.map(t => field("csrf").flatMap(core.signer.verify[CsrfToken](Purpose.Csrf, _).toOption).exists(c => c.email == admin && c.expiresAt >= t))

  /** Only back to an admin page: never elsewhere. */
  private def safeBack(back: Option[String]): String =
    back.filter(b => b == "/admin" || b.matches("/admin/people/[0-9a-f]{16}")).getOrElse("/admin")

  private def changeGrant(request: Request): UIO[Response] =
    asAdmin(request) { admin =>
      for
        field  <- Web.form(request)
        csrfOk <- validCsrf(admin, field)
        result <- (csrfOk, field("action"), field("email"), field("target")) match
                    case (false, _, _, _) => ZIO.succeed(Some("That page was open too long. Try again."))
                    case (true, Some(action @ ("add" | "remove")), Some(email), Some(target)) =>
                      Grant.problem(email, target) match
                        case Some(problem) => ZIO.succeed(Some(problem.capitalize + "."))
                        case None =>
                          val change =
                            if action == "add" then core.grants.add(email, target, admin) else core.grants.remove(email, target)
                          (change *> ZIO.logInfo(s"Grant ${if action == "add" then "added" else "removed"}: $target")
                            @@ ZIOAspect.annotated("stage", "admin")).as(None)
                            .catchAll(_ => ZIO.succeed(Some("Couldn't save that. Check the logs.")))
                    case _ => ZIO.succeed(Some("Pick an email and what to grant."))
        response <- result match
                      // Back where the tap came from, so a reload doesn't resubmit it.
                      case None        => ZIO.succeed(Web.redirect(safeBack(field("back"))))
                      case Some(error) => home(request, Some(error))
      yield response
    }

  private def dismiss(request: Request): UIO[Response] =
    asAdmin(request) { admin =>
      for
        field  <- Web.form(request)
        csrfOk <- validCsrf(admin, field)
        _      <- ZIO.when(csrfOk)(
                    ZIO.foreachDiscard(field("email").zip(field("app")))((email, app) => core.identities.dismissRequest(email, app)).ignoreLogged
                  )
      yield Web.redirect("/admin")
    }

object AdminPages:
  final case class GrantOption(target: String, label: String, detail: String)

  final case class PersonView(email: String, methods: Set[String], githubLogin: Option[String], lastSeen: Option[Instant], targets: Set[String])

  /** A stable, opaque id for a person's page: the first 16 hex digits of their email's SHA-256. */
  def personId(email: String): String =
    java.security.MessageDigest.getInstance("SHA-256")
      .digest(Grant.normalizeEmail(email).getBytes("UTF-8")).take(8).map(b => f"${b & 0xff}%02x").mkString

  def methodLabel(provider: String): String = provider match
    case "google" => "Google"
    case "github" => "GitHub"
    case "email"  => "email link"
    case "dev"    => "dev login"
    case other    => other

  private val Day = DateTimeFormatter.ofPattern("MMM d").withZone(ZoneOffset.UTC)

  def ago(t: Instant, now: Instant): String =
    val d = JDuration.between(t, now)
    if d.toMinutes < 2 then "just now"
    else if d.toMinutes < 60 then s"${d.toMinutes} minutes ago"
    else if d.toHours < 24 then s"${d.toHours} hours ago"
    else if d.toDays < 7 then s"${d.toDays} days ago"
    else Day.format(t)
